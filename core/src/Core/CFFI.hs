{-# LANGUAGE OverloadedStrings, TemplateHaskell #-}
-- | C code shared by everything that generates C: the runtime source, and
-- the wrappers that make C functions callable as milang functions (used by
-- the native backend and by the interpreter's FFI library).
module Core.CFFI (emitPreamble, runtimeSource, runtimeSplit, CGState(..), cfunctionToC, cRetTypeName, cDoubleLit, cSizedBits) where

import qualified Data.Text as T
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.List (intercalate, isInfixOf, isPrefixOf, foldl')
import Data.Char (isAlphaNum, isSpace)
import qualified Data.Set as Set
import Core.Syntax
import System.IO (Handle, hPutStr)
import Data.FileEmbed (embedStringFile)

-- | A C double literal; folding can produce IEEE infinities and NaN, which
-- Haskell would show as "Infinity"/"NaN" (not valid C).
cDoubleLit :: Double -> String
cDoubleLit d
  | isNaN d = "NAN"
  | isInfinite d = if d > 0 then "INFINITY" else "(-INFINITY)"
  | otherwise = show d

-- | A fixed-width integer literal as an int64_t C expression holding its
-- value modulo 2^64 (the runtime wraps it to the width), valid for any value
-- in the signed or unsigned 64-bit range.
cSizedBits :: Integer -> String
cSizedBits n
  | n > 9223372036854775807 = "(int64_t)" ++ show n ++ "ULL"
  | n == (-9223372036854775808) = "INT64_MIN"
  | otherwise = show n ++ "LL"

-- | Codegen state
data CGState = CGState
  { cgNextId   :: IORef Int
  , cgTopDefs  :: IORef [T.Text]   -- (as text: a large program's C, kept
                                   -- as Strings, is gigabytes)
  , cgIncludes :: IORef [String]
  }

freshId :: CGState -> IO Int
freshId st = do
  n <- readIORef (cgNextId st)
  writeIORef (cgNextId st) (n + 1)
  pure n

addTopDef :: CGState -> String -> IO ()
addTopDef st s = let t = T.pack s in t `seq` modifyIORef' (cgTopDefs st) (t :)

cfunctionToC :: CGState -> String -> CType -> [CType] -> IO String
cfunctionToC st cname retTy allParamTys = do
  let indexed = zip [0::Int ..] allParamTys
      inputParams  = [(i, t) | (i, t) <- indexed, not (isOutputParam t)]
      outputParams = [(i, t) | (i, t) <- indexed, isOutputParam t]
      nInputs = length inputParams
  case nInputs of
    0 -> cffiLeaf st cname retTy allParamTys inputParams outputParams
    _ -> cffiCurried st cname retTy allParamTys inputParams outputParams

cffiLeaf :: CGState -> String -> CType -> [CType]
         -> [(Int, CType)] -> [(Int, CType)] -> IO String
cffiLeaf st cname retTy allParamTys inputParams outputParams = do
  cid <- freshId st
  let fnName = "mi_cffi_" ++ show cid
      nInputs = length inputParams
      hasOuts = not (null outputParams)
      -- Find callback parameters and generate trampolines
      cbParams = [(i, cbRet, cbPs) | (i, CCallback cbRet cbPs) <- inputParams]
      envFields
        | nInputs <= 1 = ""
        | otherwise = concatMap (\k ->
            "  MiVal _a" ++ show k ++ ";\n") [0..nInputs-2]
      envStruct
        | nInputs <= 1 = ""
        | otherwise = "struct " ++ fnName ++ "_env {\n" ++ envFields ++ "};\n\n"
      envCast
        | nInputs <= 1 = ""
        | otherwise = "  struct " ++ fnName ++ "_env *_e = (struct " ++ fnName ++ "_env *)_env;\n"
      envUnpack
        | nInputs <= 1 = ""
        | otherwise = concatMap (\k ->
            "  MiVal _a" ++ show k ++ " = _e->_a" ++ show k ++ ";\n") [0..nInputs-2]
      inputArgExpr k
        | nInputs == 0 = error "no inputs"
        | nInputs == 1 = "_arg"
        | k == nInputs - 1 = "_arg"
        | otherwise = "_a" ++ show k
      outDecls = concatMap (\(i, t) ->
        case t of
          COut (CPtr tname) ->
            let tn = T.unpack tname
            in "  " ++ tn ++ " *_out_" ++ show i ++ " = mi_alloc(sizeof(" ++ tn ++ "));\n" ++
               "  memset(_out_" ++ show i ++ ", 0, sizeof(" ++ tn ++ "));\n"
          COut ct ->
            "  " ++ cOutDeclType ct ++ " _out_" ++ show i ++ " = 0;\n"
          CLenOut tn ->
            "  " ++ T.unpack tn ++ " _out_" ++ show i ++ " = 0;\n"
          _ -> "") outputParams
      -- outputs in the result record (a length goes with the returned bytes)
      recordOuts = [o | o@(_, t) <- outputParams, not (isLenOut t)]
      isLenOut (CLenOut _) = True
      isLenOut _ = False

  -- Generate trampolines for callback parameters
  cbTrampolines <- mapM (\(cbIdx, cbRet', cbPs') -> do
    let inputIdx = length [() | (j, _) <- inputParams, j < cbIdx]
        trampolineName = fnName ++ "_cb" ++ show inputIdx
        closureGlobal = "static MiVal *" ++ trampolineName ++ "_closure = NULL;\n"
        trampolineCode = genTrampoline trampolineName cbRet' cbPs'
        -- Code to set the closure global before the call
        -- (one malloc'd slot, pinned once: it must not live in the arena,
        -- which a collection frees)
        setupCode = "  if (!" ++ trampolineName ++ "_closure) { " ++
                      trampolineName ++ "_closure = mi_safe_malloc(sizeof(MiVal)); " ++
                      "mi_gc_pin(" ++ trampolineName ++ "_closure); }\n" ++
                    "  *" ++ trampolineName ++ "_closure = " ++ inputArgExpr inputIdx ++ ";\n"
    pure (cbIdx, inputIdx, trampolineName, closureGlobal ++ trampolineCode, setupCode)
    ) cbParams

  let cbTrampolineMap = Map.fromList [(idx, tn) | (_, idx, tn, _, _) <- cbTrampolines]
      cbTrampolineDefs = concatMap (\(_, _, _, code, _) -> code) cbTrampolines
      cbSetupCode = concatMap (\(_, _, _, _, setup) -> setup) cbTrampolines
      cArgList = intercalate ", " $ map (\(origIdx, t) ->
        if isOutputParam t
          then case t of
            COut (CPtr _) -> "_out_" ++ show origIdx  -- already a T*, pass directly
            _ -> "&_out_" ++ show origIdx
          else let inputIdx = length [() | (j, _) <- inputParams, j < origIdx]
               in case Map.lookup inputIdx cbTrampolineMap of
                    -- via void*: header callback types may carry qualifiers
                    -- (const void *) that CType does not record
                    Just tn -> "(void *)" ++ tn ++ "_trampoline"
                    Nothing -> case t of
                      -- a pointer known to point to another type is refused
                      CPtr base | Just tag <- ptrTypeTag base ->
                        "mi_typed_ptr(" ++ inputArgExpr inputIdx ++ ", " ++ show tag ++ ", " ++ show cname ++ ")"
                      _ -> miToCArg t (inputArgExpr inputIdx)
        ) (zip [0..] allParamTys)
      callExpr = cname ++ "(" ++ cArgList ++ ")"
      returnExpr
        | CBytes li fr <- retTy =
            -- copy the bytes (exactly the length C reported), then free them
            "({ const void *_ret = " ++ callExpr ++ ";\n" ++
            "  MiVal _bytes = _ret ? mi_stringn((const char *)_ret, (int)_out_" ++ show li ++ ") : mi_stringn(\"\", 0);\n" ++
            (if T.null fr then "" else "  if (_ret) " ++ T.unpack fr ++ "((void *)_ret);\n") ++
            (if null recordOuts then "  _bytes; })"
             else "  " ++ buildOutRecordWithValue "_bytes" recordOuts ++ " })")
        | not hasOuts = cRetToMi retTy callExpr
        | retTy == CVoid =
            "(" ++ callExpr ++ ",\n" ++ buildOutRecord outputParams ++ ")"
        | otherwise =
            "({ " ++ cRetTypeName retTy ++ " _ret = " ++ callExpr ++ ";\n" ++
            buildOutRecordWithRet retTy outputParams ++ " })"
      fnDef = cbTrampolineDefs ++ envStruct ++
              "static MiVal " ++ fnName ++ "(MiVal _arg, void *_env) {\n" ++
              (if nInputs == 0 then "  (void)_arg; " else "") ++
              (if nInputs <= 1 then "  (void)_env;\n" else "") ++
              envCast ++ envUnpack ++ outDecls ++ cbSetupCode ++
              "  return " ++ returnExpr ++ ";\n}\n\n"
  addTopDef st fnDef
  pure $ "mi_native(" ++ fnName ++ ")"

-- | Generate a C trampoline function for a callback parameter.
-- Includes arena mark/reset to prevent memory growth when C code
-- calls the callback in a loop.
genTrampoline :: String -> CType -> [CType] -> String
genTrampoline name retTy paramTys =
  let cRetStr = cRetTypeName retTy
      paramDecls = intercalate ", " $
        zipWith (\i t -> cRetTypeName t ++ " _a" ++ show i) [0::Int ..] paramTys
      -- Build chained mi_apply calls: mi_apply(mi_apply(closure, a0), a1)
      applyChain = foldl' (\acc (i, t) ->
        let argConv = cRetToMi t ("_a" ++ show i)
        in "mi_apply(" ++ acc ++ ", " ++ argConv ++ ")"
        ) ("*" ++ name ++ "_closure") (zip [0::Int ..] paramTys)
      markLine = "  MiArenaMark _cb_mark = mi_arena_mark();\n"
      resetLine = "  mi_arena_reset(_cb_mark);\n"
      bodyStr = case retTy of
        CVoid ->
          markLine ++
          "  " ++ applyChain ++ ";\n" ++
          resetLine
        CString ->
          markLine ++
          "  MiVal _result = " ++ applyChain ++ ";\n" ++
          "  free(" ++ name ++ "_last_str);\n" ++
          "  " ++ name ++ "_last_str = strdup(_result.as.str.data);\n" ++
          resetLine ++
          "  return " ++ name ++ "_last_str;\n"
        _ ->
          markLine ++
          "  MiVal _result = " ++ applyChain ++ ";\n" ++
          "  " ++ cRetStr ++ " _ret = " ++ miValToC retTy "_result" ++ ";\n" ++
          resetLine ++
          "  return _ret;\n"
      strGlobal = case retTy of
        CString -> "static char *" ++ name ++ "_last_str = NULL;\n"
        _ -> ""
  in strGlobal ++
     "static " ++ cRetStr ++ " " ++ name ++ "_trampoline(" ++ paramDecls ++ ") {\n" ++
     bodyStr ++ "}\n\n"

-- | Map CInt bit width to C type name
cIntTypeName :: Int -> String
cIntTypeName 8  = "int8_t"
cIntTypeName 16 = "int16_t"
cIntTypeName 32 = "int"
cIntTypeName 64 = "int64_t"
cIntTypeName _  = "int64_t"

-- | Map CUInt bit width to C type name
cUIntTypeName :: Int -> String
cUIntTypeName 8  = "uint8_t"
cUIntTypeName 16 = "uint16_t"
cUIntTypeName 32 = "unsigned int"
cUIntTypeName 64 = "uint64_t"
cUIntTypeName _  = "uint64_t"

-- | C type name for out-parameter declarations
cOutDeclType :: CType -> String
cOutDeclType (CInt w)  = cIntTypeName w
cOutDeclType (CUInt w) = cUIntTypeName w
cOutDeclType CLong     = "long"
cOutDeclType CULong    = "unsigned long"
cOutDeclType CFloat    = "double"
cOutDeclType CFloat32  = "float"
cOutDeclType (CPtr t)  = T.unpack t ++ " *"
cOutDeclType _         = "int"

-- | Extract a C value from a MiVal (reverse of cRetToMi)
miValToC :: CType -> String -> String
miValToC (CInt w) name  = "(" ++ cIntTypeName w ++ ")((" ++ name ++ ".type == MI_SIZED_INT) ? (" ++ name ++ ".as.sized.is_big ? mi_bn_to_i64(" ++ name ++ ".as.sized.big) : " ++ name ++ ".as.sized.i) : " ++ name ++ ".as.i)"
miValToC (CUInt w) name = "(" ++ cUIntTypeName w ++ ")((uint64_t)((" ++ name ++ ".type == MI_SIZED_INT) ? (" ++ name ++ ".as.sized.is_big ? mi_bn_to_i64(" ++ name ++ ".as.sized.big) : " ++ name ++ ".as.sized.i) : " ++ name ++ ".as.i))"
miValToC CLong name     = "(long)((" ++ name ++ ".type == MI_SIZED_INT) ? (" ++ name ++ ".as.sized.is_big ? mi_bn_to_i64(" ++ name ++ ".as.sized.big) : " ++ name ++ ".as.sized.i) : " ++ name ++ ".as.i)"
miValToC CULong name    = "(unsigned long)((uint64_t)((" ++ name ++ ".type == MI_SIZED_INT) ? (" ++ name ++ ".as.sized.is_big ? mi_bn_to_i64(" ++ name ++ ".as.sized.big) : " ++ name ++ ".as.sized.i) : " ++ name ++ ".as.i))"
miValToC CFloat name    = "(double)(" ++ name ++ ".as.f)"
miValToC CFloat32 name  = "(float)(" ++ name ++ ".as.f32)"
miValToC CString name   = name ++ ".as.str.data"
miValToC (CPtr _) name  = name ++ ".as.ptr"
miValToC CVoid _        = ""
miValToC _ name         = name ++ ".as.i"

buildOutRecord :: [(Int, CType)] -> String
buildOutRecord outs =
  let n = length outs
      fields = concatMap (\(idx, (i, t)) ->
        let val = outToMi t ("_out_" ++ show i)
        in "    _fields[" ++ show idx ++ "] = " ++ val ++ ";\n") (zip [0..] outs)
      names = concatMap (\(i, _) -> "\"out" ++ show i ++ "\", ") outs
  in "({\n    MiVal *_fields = mi_alloc(" ++ show n ++ " * sizeof(MiVal));\n" ++
     "    static const char *_names[] = {" ++ names ++ "};\n" ++ fields ++
     "    MiVal _r; _r.type = MI_RECORD; _r.as.rec.fixed_names = 0; _r.as.rec.tag = \"Result\";" ++
     " _r.as.rec.names = _names; _r.as.rec.fields = _fields;" ++
     " _r.as.rec.nfields = " ++ show n ++ "; _r;\n  })"

buildOutRecordWithRet :: CType -> [(Int, CType)] -> String
buildOutRecordWithRet retTy outs = buildOutRecordWithValue (cRetToMi retTy "_ret") outs

-- | {value = v; out1 = ...; ...} for a result value given as a C expression
buildOutRecordWithValue :: String -> [(Int, CType)] -> String
buildOutRecordWithValue retVal outs =
  let n = 1 + length outs
      retField = "    _fields[0] = " ++ retVal ++ ";\n"
      outFields = concatMap (\(idx, (i, t)) ->
        let val = outToMi t ("_out_" ++ show (i :: Int))
        in "    _fields[" ++ show ((idx :: Int) + 1) ++ "] = " ++ val ++ ";\n")
        (zip [0..] outs)
      names = "\"value\", " ++ concatMap (\(i, _) -> "\"out" ++ show i ++ "\", ") outs
  in "MiVal *_fields = mi_alloc(" ++ show n ++ " * sizeof(MiVal));\n" ++
     "  static const char *_names[] = {" ++ names ++ "};\n" ++
     retField ++ outFields ++
     "  MiVal _r; _r.type = MI_RECORD; _r.as.rec.fixed_names = 0; _r.as.rec.tag = \"Result\";" ++
     " _r.as.rec.names = _names; _r.as.rec.fields = _fields;" ++
     " _r.as.rec.nfields = " ++ show n ++ "; _r;"

outToMi :: CType -> String -> String
outToMi (COut ct) name = cRetToMi ct name
outToMi t name         = cRetToMi t name

cRetTypeName :: CType -> String
cRetTypeName (CInt w) = cIntTypeName w
cRetTypeName (CUInt w) = cUIntTypeName w
cRetTypeName CLong   = "long"
cRetTypeName CULong  = "unsigned long"
cRetTypeName CFloat  = "double"
cRetTypeName CFloat32 = "float"
cRetTypeName CString = "char *"
cRetTypeName (CPtr _) = "void *"
cRetTypeName CVoid   = "void"
cRetTypeName (COut ct) = cOutDeclType ct
cRetTypeName (CStruct name _) = T.unpack name
cRetTypeName (CStructPtr name _) = T.unpack name ++ " *"
cRetTypeName (CCallback _ _) = "void*"  -- function pointers as opaque
cRetTypeName (CBytes _ _) = "const void *"
cRetTypeName (CLenOut t) = T.unpack t
cRetTypeName CStrNonNull = "char *"

cffiCurried :: CGState -> String -> CType -> [CType]
            -> [(Int, CType)] -> [(Int, CType)] -> IO String
cffiCurried st cname retTy allParamTys inputParams outputParams = do
  let nInputs = length inputParams
  leafCode <- cffiLeaf st cname retTy allParamTys inputParams outputParams
  if nInputs == 1
    then pure leafCode
    else do
      leafFnName <- do
        n <- readIORef (cgNextId st)
        pure $ "mi_cffi_" ++ show (n - 1)
      ids <- mapM (\_ -> freshId st) [0..nInputs-2]
      let wrapperNames = map (\i -> "mi_cffi_" ++ show i) ids
      mapM_ (\k -> do
        let fnName = wrapperNames !! k
            envName = fnName ++ "_env"
            nextName = if k == nInputs - 2 then leafFnName else wrapperNames !! (k + 1)
            nextEnvName = nextName ++ "_env"
        if k == 0
          then do
            let nextNFields = show 1
                fnDef = "static MiVal " ++ fnName ++ "(MiVal _arg, void *_env) {\n" ++
                        "  (void)_env;\n" ++
                        "  struct " ++ nextEnvName ++ " *_ne = mi_nenv_alloc(sizeof(struct " ++ nextEnvName ++ "));\n" ++
                        "  _ne->_a0 = _arg;\n" ++
                        "  return mi_native_env_n(" ++ nextName ++ ", _ne, " ++ nextNFields ++ ");\n}\n\n"
            addTopDef st fnDef
          else do
            let envFields = concatMap (\i -> "  MiVal _a" ++ show i ++ ";\n") [0..k-1]
                envStruct = "struct " ++ envName ++ " {\n" ++ envFields ++ "};\n\n"
                envCast = "  struct " ++ envName ++ " *_e = (struct " ++ envName ++ " *)_env;\n"
                nextNFields = show (k + 1)
                allocNext = "  struct " ++ nextEnvName ++ " *_ne = mi_nenv_alloc(sizeof(struct " ++ nextEnvName ++ "));\n" ++
                            concatMap (\i -> "  _ne->_a" ++ show i ++ " = _e->_a" ++ show i ++ ";\n") [0..k-1] ++
                            "  _ne->_a" ++ show k ++ " = _arg;\n"
                fnDef = envStruct ++
                        "static MiVal " ++ fnName ++ "(MiVal _arg, void *_env) {\n" ++
                        envCast ++ allocNext ++
                        "  return mi_native_env_n(" ++ nextName ++ ", _ne, " ++ nextNFields ++ ");\n}\n\n"
            addTopDef st fnDef
        ) (reverse [0..nInputs-2])
      pure $ "mi_native(" ++ wrapperNames !! 0 ++ ")"

-- | The type name a pointer to base carries (and is checked against): a
-- named type such as Nd, sqlite3 or FILE, without const / struct.
-- Pointers to primitive types (void, char, int, uint8_t, ...) are buffers
-- whose types C code mixes freely: they carry none.
ptrTypeTag :: T.Text -> Maybe String
ptrTypeTag base = case filter (`notElem` qualifiers) (T.words base) of
  [w] | T.all (\c -> c == '_' || c `elem` ['a'..'z'] || c `elem` ['A'..'Z'] || c `elem` ['0'..'9']) w
      , not (T.null w)
      , w `notElem` primitives
      , not (isStdIntT w) -> Just (T.unpack w)
  _ -> Nothing
  where
    qualifiers = ["const", "volatile", "restrict", "struct", "union", "enum"]
    primitives = ["void", "char", "short", "int", "long", "float", "double", "signed", "unsigned"
                 , "bool", "_Bool", "wchar_t", "size_t", "ssize_t", "ptrdiff_t", "intptr_t"
                 , "uintptr_t", "off_t", "time_t"]
    isStdIntT w = any (`T.isPrefixOf` w) ["int", "uint"] && "_t" `T.isSuffixOf` w

cRetToMi :: CType -> String -> String
cRetToMi (CInt w) expr  = "mi_sized_int((int64_t)(" ++ expr ++ "), " ++ show w ++ ", 1)"
cRetToMi (CUInt w) expr = "mi_sized_int((int64_t)(" ++ expr ++ "), " ++ show w ++ ", 0)"
cRetToMi CLong expr      = "mi_sized_int((int64_t)(" ++ expr ++ "), 64, 1)"
cRetToMi CULong expr     = "mi_sized_int((int64_t)(" ++ expr ++ "), 64, 0)"
cRetToMi CFloat expr     = "mi_float((double)(" ++ expr ++ "))"
cRetToMi CFloat32 expr   = "mi_float32((float)(" ++ expr ++ "))"
cRetToMi CString expr    = "mi_nullable_str(" ++ expr ++ ")"
cRetToMi CStrNonNull expr = "({ const char *_sn = " ++ expr ++ "; _sn ? mi_string(_sn) : mi_stringn(\"\", 0); })"
cRetToMi (CBytes _ _) _  = "mi_stringn(\"\", 0)"  -- (handled where the length is known)
cRetToMi (CLenOut _) _   = "mi_int(0)"
cRetToMi CVoid expr      = "(" ++ expr ++ ", mi_int(0))"
cRetToMi (CPtr base) expr = case ptrTypeTag base of
  Just tag -> "mi_nullable_ptr_t((void*)(" ++ expr ++ "), " ++ show tag ++ ")"
  Nothing  -> "mi_nullable_ptr((void*)(" ++ expr ++ "))"
cRetToMi (COut _) _      = "mi_int(0)"
cRetToMi (CCallback _ _) expr = "mi_pointer((void*)(" ++ expr ++ "))"
cRetToMi (CStruct name fields) expr =
  "({ " ++ T.unpack name ++ " _s = " ++ expr ++ "; " ++
  "mi_struct_to_record(" ++ show (length fields) ++ ", " ++
  "(const char*[]){" ++ intercalate ", " [show (T.unpack fn) | (fn, _) <- fields] ++ "}, " ++
  "(MiVal[]){" ++ intercalate ", " [cRetToMiRaw ft ("_s." ++ T.unpack fn) | (fn, ft) <- fields] ++ "}); })"
cRetToMi (CStructPtr name fields) expr =
  "({ " ++ T.unpack name ++ " *_sp = " ++ expr ++ "; " ++
  "(_sp == NULL) ? mi_record(\"Nothing\", 0, NULL, NULL) : " ++
  "mi_struct_to_record(" ++ show (length fields) ++ ", " ++
  "(const char*[]){" ++ intercalate ", " [show (T.unpack fn) | (fn, _) <- fields] ++ "}, " ++
  "(MiVal[]){" ++ intercalate ", " [cRetToMiRaw ft ("_sp->" ++ T.unpack fn) | (fn, ft) <- fields] ++ "}); })"

-- | Like cRetToMi but keeps pointers as raw MI_POINTER (no Maybe wrapping).
-- Used for struct field extraction where pointers are part of a known layout.
cRetToMiRaw :: CType -> String -> String
cRetToMiRaw (CPtr _) expr = "mi_pointer((void*)(" ++ expr ++ "))"
cRetToMiRaw CString expr = "mi_string(" ++ expr ++ ")"
cRetToMiRaw t expr = cRetToMi t expr

miToCArg :: CType -> String -> String
miToCArg (CInt w) name  = "(" ++ cIntTypeName w ++ ")((" ++ name ++ ".type == MI_SIZED_INT) ? (" ++ name ++ ".as.sized.is_big ? mi_bn_to_i64(" ++ name ++ ".as.sized.big) : " ++ name ++ ".as.sized.i) : " ++ name ++ ".as.i)"
miToCArg (CUInt w) name = "(" ++ cUIntTypeName w ++ ")((uint64_t)((" ++ name ++ ".type == MI_SIZED_INT) ? (" ++ name ++ ".as.sized.is_big ? mi_bn_to_i64(" ++ name ++ ".as.sized.big) : " ++ name ++ ".as.sized.i) : " ++ name ++ ".as.i))"
miToCArg CLong name     = "(long)((" ++ name ++ ".type == MI_SIZED_INT) ? (" ++ name ++ ".as.sized.is_big ? mi_bn_to_i64(" ++ name ++ ".as.sized.big) : " ++ name ++ ".as.sized.i) : " ++ name ++ ".as.i)"
miToCArg CULong name    = "(unsigned long)((uint64_t)((" ++ name ++ ".type == MI_SIZED_INT) ? (" ++ name ++ ".as.sized.is_big ? mi_bn_to_i64(" ++ name ++ ".as.sized.big) : " ++ name ++ ".as.sized.i) : " ++ name ++ ".as.i))"
miToCArg CFloat name    = "mi_to_float(" ++ name ++ ")"
miToCArg CFloat32 name  = "mi_to_float32(" ++ name ++ ")"
miToCArg CString name  = "mi_maybe_str(" ++ name ++ ")"
miToCArg CVoid _       = "/* void */"
miToCArg (CPtr base) name = let b = T.unpack base in if "FILE" `isInfixOf` b then "(FILE*)mi_maybe_ptr(" ++ name ++ ")" else "mi_maybe_ptr(" ++ name ++ ")"
miToCArg (COut _) name = "&_out_" ++ name
miToCArg (CStruct sname fields) name =
  "((" ++ T.unpack sname ++ "){ " ++
  intercalate ", " ["." ++ T.unpack fn ++ " = " ++ miToCArg ft ("mi_struct_field(" ++ name ++ ", \"" ++ T.unpack fn ++ "\")") | (fn, ft) <- fields] ++
  " })"
miToCArg (CStructPtr sname fields) name =
  "((" ++ name ++ ".type == MI_RECORD && strcmp(" ++ name ++ ".as.rec.tag, \"Nothing\") == 0) ? NULL : " ++
  "(" ++ name ++ ".type == MI_RECORD && " ++ name ++ ".as.rec.nfields > 0 && " ++ name ++ ".as.rec.tag[0] == '\\0') ? " ++
  "&((" ++ T.unpack sname ++ "){ " ++
  intercalate ", " ["." ++ T.unpack fn ++ " = " ++ miToCArg ft ("mi_struct_field(" ++ name ++ ", \"" ++ T.unpack fn ++ "\")") | (fn, ft) <- fields] ++
  " }) : " ++
  "(" ++ T.unpack sname ++ " *)mi_maybe_ptr(" ++ name ++ "))"
miToCArg (CCallback _ _) _ = "/* callback handled by trampoline */"
miToCArg (CLenOut _) name = "&_out_" ++ name
miToCArg CStrNonNull name = "mi_maybe_str(" ++ name ++ ")"
miToCArg (CBytes _ _) name = "mi_maybe_str(" ++ name ++ ")"

isOutputParam :: CType -> Bool
isOutputParam (COut _)  = True
isOutputParam (CLenOut _) = True
isOutputParam _         = False

emitPreamble :: Handle -> IO ()
emitPreamble h = hPutStr h runtimeSource

-- | The runtime for a program whose C is split in several files (see
-- NativeCodegen.renderSplit): its definitions, for the file with main, and
-- its declarations, for the others. Its larger functions are defined once
-- (not static), the other files declaring them; small ones, which calls
-- inline, keep their bodies (static) in every file. (A function's body is
-- a top-level { after a ); preprocessor lines, structs and initializers
-- pass through as they are.)
runtimeSplit :: (String, String)
runtimeSplit = (concatMap defOf segs, concatMap declOf segs)
  where
    segs = cSegments runtimeSource
    large = Set.fromList [ n | SFun h b <- segs, length b > maxInlined, Just n <- [staticName h] ]
    isLarge h = maybe False (`Set.member` large) (staticName h)
    defOf sg = case sg of
      SText t -> t
      SStmt t | maybe False (`Set.member` large) (staticName t) -> unstatic t
              | otherwise -> t
      SFun h b | isLarge h -> unstatic h ++ b
               | otherwise -> h ++ b
    declOf sg = case sg of
      SFun h b | isLarge h -> unstatic h ++ ";"
               | not (isStatic h), not ("static inline " `isPrefixOf` lead h) -> h ++ ";"  -- (defined in main's file)
               | otherwise -> h ++ b
      _ -> defOf sg
    -- (characters of a function's body up to which it is copied)
    maxInlined = 400
    -- (a declaration's text after its comments and spaces)
    lead = go
      where go str = case dropWhile isSpace str of
              '/' : '/' : r -> go (dropWhile (/= '\n') r)
              '/' : '*' : r -> go (dropC r)
              r -> r
            dropC ('*' : '/' : r) = r
            dropC (_ : r) = dropC r
            dropC [] = []
    isStatic h = let r = lead h in "static " `isPrefixOf` r && not ("static inline " `isPrefixOf` r)
    staticName h
      | isStatic h, '(' `elem` lead h =
          let before = reverse (dropWhile isSpace (reverse (takeWhile (/= '(') (lead h))))
              n = reverse (takeWhile (\c -> isAlphaNum c || c == '_') (reverse before))
          in if null n then Nothing else Just n
      | otherwise = Nothing
    unstatic h =
      let r = lead h
          pre = take (length h - length r) h
      in if isStatic h then pre ++ drop 7 r else h

-- | C source in top-level pieces: text passed through (preprocessor lines,
-- comments), declarations up to their ;, and function definitions (the
-- head, and the body from its { to its })
data CSeg = SText String | SStmt String | SFun String String

cSegments :: String -> [CSeg]
cSegments = top [] ' ' True
  where
    -- pending (reversed): the declaration so far; sig: its last character
    -- outside comments and spaces; bol: only spaces so far on this line
    top pend _ _ [] = [SText (reverse pend) | not (null pend)]
    top pend sig bol str@(c : rest)
      | bol, c == '#' =
          let (line, rest') = ppLine str
          in flush pend ++ [SText line] ++ top [] ' ' True rest'
      | c == '/', ('/' : _) <- rest =
          let (cm, rest') = break (== '\n') str in top (reverse cm ++ pend) sig False rest'
      | c == '/', ('*' : _) <- rest =
          let (cm, rest') = blockComment str in top (reverse cm ++ pend) sig False rest'
      | c == '"' || c == '\'' =
          let (lit, rest') = literal c rest in top (reverse lit ++ c : pend) c False rest'
      | c == '{', sig == ')' =
          let (body, rest') = braces str in SFun (reverse pend) body : top [] '}' False rest'
      | c == '{' =
          let (body, rest') = braces str in top (reverse body ++ pend) '}' False rest'
      | c == ';' = SStmt (reverse (c : pend)) : top [] ';' False rest
      | c == '\n' = top (c : pend) sig True rest
      | isSpace c = top (c : pend) sig bol rest
      | otherwise = top (c : pend) c False rest
    flush pend = [SText (reverse pend) | not (null pend)]
    -- (a preprocessor line, with its continuations and newline)
    ppLine str = case break (== '\n') str of
      (l, '\n' : r) | not (null l), last l == '\\' -> let (more, r') = ppLine r in (l ++ "\n" ++ more, r')
                     | otherwise -> (l ++ "\n", r)
      (l, r) -> (l, r)
    -- (a /* comment */, and what follows it)
    blockComment str = let (c, r) = end (drop 2 str) in (take 2 str ++ c, r)
      where end ('*' : '/' : r) = ("*/", r)
            end (x : r) = let (c, r') = end r in (x : c, r')
            end [] = ([], [])
    -- (a string or character literal's rest, through its closing quote)
    literal q = go []
      where go acc ('\\' : x : r) = go (x : '\\' : acc) r
            go acc (x : r) | x == q = (reverse (x : acc), r)
                           | otherwise = go (x : acc) r
            go acc [] = (reverse acc, [])
    -- (from a { to its matching }, past literals and comments; braces are
    -- counted in each #if's first branch only, which the others mirror)
    braces = go (0 :: Int) [] [] True
      where
        -- (conds: for each #if open, whether its branch now counts)
        go d conds acc bol str = case str of
          [] -> (reverse acc, [])
          c : _ | bol, c == '#' ->
            let (line, r) = ppLine str
                w = takeWhile isAlphaNum (dropWhile isSpace (drop 1 line))
                conds' = case w of
                  _ | w `elem` ["if", "ifdef", "ifndef"] -> True : conds
                  _ | w `elem` ["else", "elif"] -> case conds of { _ : cs -> False : cs; [] -> [] }
                  "endif" -> drop 1 conds
                  _ -> conds
            in go d conds' (reverse line ++ acc) True r
          '/' : '/' : _ -> let (cm, r) = break (== '\n') str in go d conds (reverse cm ++ acc) False r
          '/' : '*' : _ -> let (cm, r) = blockComment str in go d conds (reverse cm ++ acc) False r
          q : r | q == '"' || q == '\'' -> let (lit, r') = literal q r in go d conds (reverse lit ++ q : acc) False r'
          '{' : r | and conds -> go (d + 1) conds ('{' : acc) False r
          '}' : r | and conds, d == 1 -> (reverse ('}' : acc), r)
                  | and conds -> go (d - 1) conds ('}' : acc) False r
          '\n' : r -> go d conds ('\n' : acc) True r
          x : r -> go d conds (x : acc) (bol && isSpace x) r

-- | The C runtime shared by both backends (core/runtime/milang_runtime.c),
-- embedded into the compiler binary at build time.
runtimeSource :: String
runtimeSource = spliceSys $(embedStringFile "runtime/milang_runtime.c")
  where
    -- The platform layer (runtime/milang_sys.c) goes where the runtime
    -- marks it, after the runtime's own includes and feature macros.
    marker = "// @MILANG_SYS@"
    spliceSys src = unlines [ if marker `isPrefixOf` l then sysSource else l | l <- lines src ]
    sysSource = $(embedStringFile "runtime/milang_sys.c")
