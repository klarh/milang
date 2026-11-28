{-# LANGUAGE OverloadedStrings, TemplateHaskell #-}
module Core.Codegen (codegen, emitPreamble, CGState(..), cfunctionToC, cRetTypeName, cDoubleLit) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Set as Set
import Data.IORef
import Data.List (intercalate, isInfixOf, foldl', nub)
import Control.Monad (when)
import qualified Data.Map.Strict as Map
import Core.Syntax
import System.IO (Handle, hPutStr, hPutStrLn)
import System.FilePath (takeFileName)
import Data.FileEmbed (embedStringFile)
import Core.Builtins (runtimeBuiltins)

-- | Operators handled by the C runtime's mi_binop
isBuiltinOp :: Text -> Bool
isBuiltinOp op = op `elem`
  [ "+", "-", "*", "/", "%", "**", "<", ">", "<=", ">=", "==", "/="
  , ":" ]

-- | A C double literal; folding can produce IEEE infinities and NaN, which
-- Haskell would show as "Infinity"/"NaN" (not valid C).
cDoubleLit :: Double -> String
cDoubleLit d
  | isNaN d = "NAN"
  | isInfinite d = if d > 0 then "INFINITY" else "(-INFINITY)"
  | otherwise = show d

-- | Codegen state
data CGState = CGState
  { cgNextId   :: IORef Int
  , cgTopDefs  :: IORef [String]
  , cgIncludes :: IORef [String]
  , cgIntCtx   :: IORef (Set.Set Text)  -- known-integer variable names for native binop
  }

newCGState :: IO CGState
newCGState = CGState <$> newIORef 0 <*> newIORef [] <*> newIORef [] <*> newIORef Set.empty

freshId :: CGState -> IO Int
freshId st = do
  n <- readIORef (cgNextId st)
  writeIORef (cgNextId st) (n + 1)
  pure n

addTopDef :: CGState -> String -> IO ()
addTopDef st s = modifyIORef (cgTopDefs st) (s :)

-- | Execute an action with a set of known-integer variable names,
-- restoring the previous context afterward.
withIntCtx :: CGState -> Set.Set Text -> IO a -> IO a
withIntCtx st ctx action = do
  old <- readIORef (cgIntCtx st)
  writeIORef (cgIntCtx st) (Set.union old ctx)
  result <- action
  writeIORef (cgIntCtx st) old
  pure result

-- | Check if an expression is known to produce an integer value.
isKnownInt :: Set.Set Text -> Expr -> Bool
isKnownInt _ (IntLit _) = True
isKnownInt _ (SizedInt _ _ _) = True
isKnownInt ctx (Name n) = Set.member n ctx
isKnownInt ctx (BinOp op l r) = isBuiltinOp op && isKnownInt ctx l && isKnownInt ctx r
isKnownInt _ _ = False

-- | Check if an expression is a simple integer initializer.
isIntInit :: Expr -> Bool
isIntInit (IntLit _) = True
isIntInit (SizedInt _ _ _) = True
isIntInit (BinOp op l r) = isBuiltinOp op && isIntInit l && isIntInit r
isIntInit _ = False

-- | Should this binding domain be skipped during codegen?
skipDomain :: Domain -> Bool
skipDomain Type  = True
skipDomain Trait = True
skipDomain Doc   = True
skipDomain Parse = True
skipDomain _     = False

-- | Should this binding be skipped entirely during codegen?
skipBinding :: Binding -> Bool
skipBinding b = skipDomain (bindDomain b) || isModuleRef (bindName b)
  where isModuleRef n = "__mod_" `T.isPrefixOf` n && "__" `T.isSuffixOf` n

-- | Generate C code from a (partially reduced) Expr
codegen :: Handle -> Set.Set Text -> Expr -> IO ()
codegen h hidden expr = do
  st <- newCGState
  mainCode <- captureIO st hidden expr
  emitPreamble h
  incs <- readIORef (cgIncludes st)
  mapM_ (\inc -> hPutStrLn h inc) (nub (reverse incs))
  defs <- readIORef (cgTopDefs st)
  mapM_ (hPutStr h) (reverse defs)
  hPutStrLn h ""
  hPutStr h mainCode

-- | Build main()
captureIO :: CGState -> Set.Set Text -> Expr -> IO String
captureIO st hidden expr = do
  ref <- newIORef ""
  let emit s = modifyIORef ref (++ s)
  let emitBuiltins = do
        mapM_ (\(n, cfn) -> emit ("  mi_env_set(_env, \"" ++ T.unpack n ++ "\", mi_native(" ++ cfn ++ "));\n")) runtimeBuiltins
        emit "\n"
  case expr of
    Namespace bs -> do
      let runtimeBs = filter (not . skipBinding) bs
      let hasMainWithArg = any isMainBinding runtimeBs
      emit "int main(int argc, char **argv) {\n"
      emit "  MiEnv *_env = mi_env_new(NULL);\n"
      emitBuiltins
      if not hasMainWithArg
        then emit "  mi_env_set(_env, \"world\", mi_build_world(argc, argv));\n"
        else pure ()
      mapM_ (\b -> do
        code <- bindingEvalCode st b
        emit code
        ) runtimeBs
      -- Re-emit native len after prelude so it handles both strings and lists
      emit "  mi_env_set(_env, \"len\", mi_native(mi_builtin_len));\n"
      emit "  mi_env_set(_env, \"strlen\", mi_native(mi_builtin_len));\n"
      emit "\n"
      if hasMainWithArg
        then do
          emit "  mi_in_eval = 1;\n"
          emit "  MiVal _world = mi_build_world(argc, argv);\n"
          emit "  MiVal _result = mi_apply(mi_env_get(_env, \"main\"), _world);\n"
          emit "  return (_result.type == MI_INT) ? (int)_result.as.i : ((_result.type == MI_SIZED_INT) ? (int)(_result.as.sized.is_big ? mi_bn_to_i64(_result.as.sized.big) : _result.as.sized.i) : 0);\n}\n"
        else do
          mapM_ (\b -> do
            let name = T.unpack (bindName b)
            if Set.member (bindName b) hidden
              then pure ()
              else emit $ "  printf(\"" ++ name ++ " = \"); mi_print_val(mi_env_get(_env, \"" ++ name ++ "\")); printf(\"\\n\");\n"
            ) runtimeBs
          emit "  return 0;\n}\n"
    _ -> do
      emit "int main(int argc, char **argv) {\n"
      emit "  (void)argc; (void)argv;\n"
      emit "  MiEnv *_env = mi_env_new(NULL);\n"
      emitBuiltins
      code <- exprToC st expr
      emit "  mi_in_eval = 1;\n"
      emit $ "  mi_print_val(mi_eval(" ++ code ++ ", _env)); printf(\"\\n\");\n"
      emit "  return 0;\n}\n"
  readIORef ref

-- | Detect a `main` binding that takes at least one parameter.
isMainBinding :: Binding -> Bool
isMainBinding b = bindName b == "main" &&
  (not (null (bindParams b)) || isLam (bindBody b))
  where
    isLam (Lam _ _) = True
    isLam _         = False

-- | Generate code to evaluate a binding and add it to _env
bindingEvalCode :: CGState -> Binding -> IO String
bindingEvalCode st b = do
  let name = T.unpack (bindName b)
  bodyExpr <- if null (bindParams b)
    then pure (bindBody b)
    else pure $ foldr Lam (bindBody b) (bindParams b)
  code0 <- exprToC st bodyExpr
  let code = withLoc (bindPos b) code0
  if bindDomain b == Lazy
    then pure $ "  { MiExpr *_thunk_body = " ++ code ++ ";\n" ++
                "    MiVal _thunk; _thunk.type = MI_CLOSURE;\n" ++
                "    _thunk.as.closure.body = _thunk_body;\n" ++
                "    _thunk.as.closure.param = \"_thunk_\";\n" ++
                "    _thunk.as.closure.env = _env;\n" ++
                "    mi_env_set(_env, \"" ++ name ++ "\", _thunk); }\n"
    else pure $ "  mi_env_set(_env, \"" ++ name ++ "\", mi_force(mi_eval(" ++ code ++ ", _env), _env));\n"

-- ── Expression → MiExpr* construction ─────────────────────────────

-- | Map builtin names to their C runtime function identifiers.
-- Used by Builtin AST node codegen to emit direct references.
builtinCNames :: Map.Map Text String
builtinCNames = Map.fromList runtimeBuiltins

-- | Wrap a C expression with source location
withLoc :: Maybe SrcPos -> String -> String
withLoc Nothing c = c
withLoc (Just pos) c = "mi_expr_loc(" ++ c ++ ", \"" ++ cEscLoc pos ++ "\")"

cEscLoc :: SrcPos -> String
cEscLoc (SrcPos f l c) = concatMap escChar f ++ ":" ++ show l ++ ":" ++ show c
  where
    escChar '\\' = "\\\\"
    escChar '"'  = "\\\""
    escChar ch   = [ch]

exprToC :: CGState -> Expr -> IO String
exprToC _ (IntLit n)
  | n > 9223372036854775807 || n < (-9223372036854775808) =
    pure $ "mi_expr_val(mi_sized_big(mi_bn_from_str(\"" ++ show n ++ "\"), 1))"
  | otherwise = pure $ "mi_expr_int(" ++ show n ++ ")"
exprToC _ (FloatLit d) = pure $ "mi_expr_float(" ++ cDoubleLit d ++ ")"
exprToC _ (SizedInt n w s)
  | w == 0 && (n > 9223372036854775807 || n < (-9223372036854775808)) =
    -- Value exceeds int64_t range, emit as string-parsed bignum
    pure $ "mi_expr_val(mi_sized_big(mi_bn_from_str(\"" ++ show n ++ "\"), " ++ (if s then "1" else "0") ++ "))"
  | otherwise = pure $ "mi_expr_sized_int(" ++ show n ++ ", " ++ show w ++ ", " ++ (if s then "1" else "0") ++ ")"
exprToC _ (SizedFloat d w)
  | w == 32 = pure $ "mi_expr_float32((float)" ++ cDoubleLit d ++ ")"
  | otherwise = pure $ "mi_expr_float(" ++ cDoubleLit d ++ ")"
exprToC _ (StringLit s) = pure $ "mi_expr_string(" ++ cStringLit (T.unpack s) ++ ")"
exprToC _ (Name n)
  | "__mod_" `T.isPrefixOf` n && "__" `T.isSuffixOf` n =
    pure "mi_expr_string(\"<closure>\")"  -- circular module reference placeholder
  | otherwise = pure $ "mi_expr_name(\"" ++ T.unpack n ++ "\")"

-- | Builtin: emit a direct reference to the C builtin function,
-- bypassing env lookup so module-level shadows don't intercept.
exprToC _ (Builtin n) =
  case Map.lookup n builtinCNames of
    Just cfn -> pure $ "mi_expr_val(mi_native(" ++ cfn ++ "))"
    Nothing  -> pure $ "mi_expr_name(\"" ++ T.unpack n ++ "\")"

exprToC st (BinOp op l r)
  | not (isBuiltinOp op) = do
    fc <- exprToC st (Name op)
    lc <- exprToC st l
    rc <- exprToC st r
    pure $ "mi_expr_app(mi_expr_app(" ++ fc ++ ", " ++ lc ++ "), " ++ rc ++ ")"
  | otherwise = do
    intCtx <- readIORef (cgIntCtx st)
    lc <- exprToC st l
    rc <- exprToC st r
    if not (Set.null intCtx)
      then pure $ "mi_expr_native_binop(\"" ++ T.unpack op ++ "\", " ++ lc ++ ", " ++ rc ++ ")"
      else pure $ "mi_expr_binop(\"" ++ T.unpack op ++ "\", " ++ lc ++ ", " ++ rc ++ ")"

-- | Detect fold/range → for-loop pattern:
--   App(App(App(Name "fold"), Lam acc (Lam iter body)), init,
--       App(App(App(Name "range_helper"), start), end), Record "Nil" []))
exprToC st expr
  | Just (accName, iterName, body, initE, startE, endE) <- matchFoldRange expr = do
    initC  <- exprToC st initE
    startC <- exprToC st startE
    endC   <- exprToC st endE
    -- both iter_var and acc_var assumed int; native_binop type-checks at runtime
    let intVars = Set.fromList [iterName, accName]
    bodyC  <- withIntCtx st intVars (exprToC st body)
    pure $ "mi_expr_for_range(\"" ++ T.unpack accName ++ "\", \"" ++
           T.unpack iterName ++ "\", " ++ initC ++ ", " ++ startC ++ ", " ++
           endC ++ ", " ++ bodyC ++ ")"

exprToC st (App f x) = do
  fc <- exprToC st f
  xc <- exprToC st x
  pure $ "mi_expr_app(" ++ fc ++ ", " ++ xc ++ ")"

exprToC st (Lam param body) = do
  bc <- exprToC st body
  pure $ "mi_expr_lam(\"" ++ T.unpack param ++ "\", " ++ bc ++ ")"

-- | Detect tail-recursive With binding → EXPR_TAIL_LOOP
exprToC st expr
  | Just (funcName, params, initExprs, bodyExpr) <- matchTailLoop expr = do
    let nparams = length params
    initCs <- mapM (exprToC st) initExprs
    -- Params whose init exprs are integer are known-int inside the loop body
    let intParams = Set.fromList params  -- all tail-loop params assumed int; native_binop type-checks at runtime
    bodyC  <- withIntCtx st intParams (tailBodyToC st funcName nparams bodyExpr)
    let paramStrs = map (\p -> "\"" ++ T.unpack p ++ "\"") params
    pure $ "mi_expr_tail_loop(" ++ show nparams ++ ", " ++
           "(char*[]){" ++ intercalate ", " paramStrs ++ "}, " ++
           "(MiExpr*[]){" ++ intercalate ", " initCs ++ "}, " ++
           bodyC ++ ")"

exprToC st (With body bindings) = do
  bc <- exprToC st body
  bindCodes <- mapM (bindingStructToC st) (filter (not . skipBinding) bindings)
  pure $ "mi_expr_with(" ++ bc ++ ", " ++ show (length bindCodes) ++ ", " ++
    intercalate ", " bindCodes ++ ")"

exprToC st (Record tag bindings) = do
  bindCodes <- mapM (bindingStructToC st) (filter (not . skipBinding) bindings)
  pure $ "mi_expr_record(\"" ++ T.unpack tag ++ "\", " ++ show (length bindCodes) ++
    (if null bindCodes then "" else ", " ++ intercalate ", " bindCodes) ++ ")"

exprToC st (FieldAccess e field) = do
  ec <- exprToC st e
  pure $ "mi_expr_field(" ++ ec ++ ", \"" ++ T.unpack field ++ "\")"

exprToC st (Namespace bindings) = do
  bindCodes <- mapM (bindingStructToC st) (filter (not . skipBinding) bindings)
  let args = if null bindCodes then "" else ", " ++ intercalate ", " bindCodes
  pure $ "mi_expr_namespace(" ++ show (length bindCodes) ++ args ++ ")"

-- | Detect the double-case truthiness pattern from `if cond then else`:
--   Case (Case cond [False→0, Nil→0, Nothing→0, 0→0, ""→0, _→1])
--        [0→else, _→then]
exprToC st (Case (Case cond innerAlts) [Alt (PLit (IntLit 0)) Nothing elseBr, Alt PWild Nothing thenBr])
  | isTruthinessCase innerAlts = do
    cc <- exprToC st cond
    tc <- exprToC st thenBr
    ec <- exprToC st elseBr
    pure $ "mi_expr_if(" ++ cc ++ ", " ++ tc ++ ", " ++ ec ++ ")"

exprToC st (Case scrut alts) = do
  sc <- exprToC st scrut
  altCodes <- mapM (altToC st) alts
  pure $ "mi_expr_case(" ++ sc ++ ", " ++ show (length alts) ++ ", " ++
    intercalate ", " altCodes ++ ")"

exprToC st (Thunk body) = do
  bc <- exprToC st body
  pure $ "mi_expr_thunk(" ++ bc ++ ")"

exprToC st (ListLit es) = exprToC st (listLitToCons es)
  where
    listLitToCons []     = Record "Nil" []
    listLitToCons (x:xs) = Record "Cons" [mkBind "head" x, mkBind "tail" (listLitToCons xs)]

-- A reduction error (e.g. division by zero found at compile time) aborts when
-- evaluated, exactly like the native backend's mi_error.
exprToC _ (Error msg) = pure $ "mi_expr_app(mi_expr_val(mi_native(mi_raise_error)), mi_expr_string(" ++ cStringLit (T.unpack msg) ++ "))"
exprToC _ (Import path) = pure $ "mi_expr_string(" ++ cStringLit ("unresolved import: " ++ T.unpack path) ++ ")"
exprToC st (Quote e) = exprToC st e   -- should be reduced to records already
exprToC st (Splice e) = exprToC st e  -- should be reduced away already

exprToC st (CFunction hdr cname retTy paramTys standardImport) = do
  let hdrStr = T.unpack hdr
      inc = if standardImport then "<" ++ hdrStr ++ ">" else show hdrStr
  when (not (T.null hdr)) $
    modifyIORef (cgIncludes st) (("#include " ++ inc) :)
  -- Include <wchar.h> when any parameter/return type mentions wchar_t so
  -- wide-character functions (fgetws, etc.) are declared on platforms
  -- where they live in wchar.h.
  let usesWchar t = case t of
        CPtr name -> name == "wchar_t"
        _         -> False
      anyWchar = usesWchar retTy || any usesWchar paramTys
  when anyWchar $ modifyIORef (cgIncludes st) (("#include <wchar.h>") :)

  -- Detect accessor pattern: __acc:StructType:field.path
  actualCName <- case T.stripPrefix "__acc:" cname of
    Just spec -> do
      let (structType, rest) = T.breakOn ":" spec
          fieldPath = T.drop 1 rest
      cid <- freshId st
      let fnName = "mi_acc_" ++ show cid
          accExpr = "((" ++ T.unpack structType ++ "*)_p)->" ++ T.unpack fieldPath
          fnDef = "static inline " ++ cRetTypeName retTy ++ " " ++ fnName ++
                  "(void *_p) {\n  return (" ++ cRetTypeName retTy ++ ")(" ++ accExpr ++ ");\n}\n\n"
      addTopDef st fnDef
      pure fnName
    Nothing -> pure (T.unpack cname)

  nativeCode <- cfunctionToC st actualCName retTy paramTys
  pure $ "mi_expr_val(" ++ nativeCode ++ ")"

-- | Escape a string for C
cStringLit :: String -> String
cStringLit s = "\"" ++ concatMap esc s ++ "\""
  where
    esc '"'  = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\t' = "\\t"
    esc '\r' = "\\r"
    esc '\0' = "\\0"
    esc c | c < ' '  = "\\x" ++ showHex2 (fromEnum c)
          | otherwise = [c]
    showHex2 n = [hexDigit (n `div` 16), hexDigit (n `mod` 16)]
    hexDigit d | d < 10    = toEnum (fromEnum '0' + d)
               | otherwise = toEnum (fromEnum 'a' + d - 10)

-- ── C FFI codegen (native closures) ──────────────────────────────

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
          _ -> "") outputParams

  -- Generate trampolines for callback parameters
  cbTrampolines <- mapM (\(cbIdx, cbRet', cbPs') -> do
    let inputIdx = length [() | (j, _) <- inputParams, j < cbIdx]
        trampolineName = fnName ++ "_cb" ++ show inputIdx
        closureGlobal = "static MiVal *" ++ trampolineName ++ "_closure = NULL;\n"
        trampolineCode = genTrampoline trampolineName cbRet' cbPs'
        -- Code to set the closure global before the call
        setupCode = "  " ++ trampolineName ++ "_closure = mi_alloc(sizeof(MiVal));\n" ++
                    "  *" ++ trampolineName ++ "_closure = " ++ inputArgExpr inputIdx ++ ";\n" ++
                    "  mi_gc_pin(" ++ trampolineName ++ "_closure);\n"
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
                    Just tn -> tn ++ "_trampoline"
                    Nothing -> miToCArg t (inputArgExpr inputIdx)
        ) (zip [0..] allParamTys)
      callExpr = cname ++ "(" ++ cArgList ++ ")"
      returnExpr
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
     "    MiVal _r; _r.type = MI_RECORD; _r.as.rec.tag = \"Result\";" ++
     " _r.as.rec.names = _names; _r.as.rec.fields = _fields;" ++
     " _r.as.rec.nfields = " ++ show n ++ "; _r;\n  })"

buildOutRecordWithRet :: CType -> [(Int, CType)] -> String
buildOutRecordWithRet retTy outs =
  let n = 1 + length outs
      retField = "    _fields[0] = " ++ cRetToMi retTy "_ret" ++ ";\n"
      outFields = concatMap (\(idx, (i, t)) ->
        let val = outToMi t ("_out_" ++ show (i :: Int))
        in "    _fields[" ++ show ((idx :: Int) + 1) ++ "] = " ++ val ++ ";\n")
        (zip [0..] outs)
      names = "\"value\", " ++ concatMap (\(i, _) -> "\"out" ++ show i ++ "\", ") outs
  in "MiVal *_fields = mi_alloc(" ++ show n ++ " * sizeof(MiVal));\n" ++
     "  static const char *_names[] = {" ++ names ++ "};\n" ++
     retField ++ outFields ++
     "  MiVal _r; _r.type = MI_RECORD; _r.as.rec.tag = \"Result\";" ++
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

cRetToMi :: CType -> String -> String
cRetToMi (CInt w) expr  = "mi_sized_int((int64_t)(" ++ expr ++ "), " ++ show w ++ ", 1)"
cRetToMi (CUInt w) expr = "mi_sized_int((int64_t)(" ++ expr ++ "), " ++ show w ++ ", 0)"
cRetToMi CLong expr      = "mi_sized_int((int64_t)(" ++ expr ++ "), 64, 1)"
cRetToMi CULong expr     = "mi_sized_int((int64_t)(" ++ expr ++ "), 64, 0)"
cRetToMi CFloat expr     = "mi_float((double)(" ++ expr ++ "))"
cRetToMi CFloat32 expr   = "mi_float32((float)(" ++ expr ++ "))"
cRetToMi CString expr    = "mi_nullable_str(" ++ expr ++ ")"
cRetToMi CVoid expr      = "(" ++ expr ++ ", mi_int(0))"
cRetToMi (CPtr _) expr   = "mi_nullable_ptr((void*)(" ++ expr ++ "))"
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

isOutputParam :: CType -> Bool
isOutputParam (COut _)  = True
isOutputParam _         = False

-- | Convert a Binding to C MiBinding struct
bindingStructToC :: CGState -> Binding -> IO String
bindingStructToC st b = do
  bc <- exprToC st (bindBody b)
  let bc' = withLoc (bindPos b) bc
  let lazyFlag = if bindDomain b == Lazy then "1" else "0"
  pure $ "mi_binding(\"" ++ T.unpack (bindName b) ++ "\", " ++ lazyFlag ++ ", " ++
    show (length (bindParams b)) ++
    concatMap (\p -> ", \"" ++ T.unpack p ++ "\"") (bindParams b) ++
    ", " ++ bc' ++ ")"

-- | Convert an Alt to C MiAlt struct
altToC :: CGState -> Alt -> IO String
altToC st (Alt pat guard body) = do
  pc <- patToC pat
  bc <- exprToC st body
  gc <- case guard of
    Nothing -> pure "NULL"
    Just g  -> exprToC st g
  pure $ "mi_alt(" ++ pc ++ ", " ++ gc ++ ", " ++ bc ++ ")"

-- | Convert a Pat to C MiPat
patToC :: Pat -> IO String
patToC (PVar v) = pure $ "mi_pat_var(\"" ++ T.unpack v ++ "\")"
patToC PWild = pure "mi_pat_wild()"
patToC (PLit (IntLit n)) = pure $ "mi_pat_int(" ++ show n ++ ")"
patToC (PLit (StringLit s)) = pure $ "mi_pat_string(" ++ cStringLit (T.unpack s) ++ ")"
patToC (PLit _) = pure "mi_pat_wild()"
patToC (PRec tag fields_) = do
  fieldCodes <- mapM (\(f, p) -> do
    pc <- patToC p
    pure $ "\"" ++ T.unpack f ++ "\", " ++ pc
    ) fields_
  pure $ "mi_pat_rec(\"" ++ T.unpack tag ++ "\", " ++ show (length fields_) ++
    (if null fields_ then "" else ", " ++ intercalate ", " fieldCodes) ++ ")"
patToC (PList pats mrest) = patToC (plistToConsPat pats mrest)
  where
    plistToConsPat [] Nothing      = PRec "Nil" []
    plistToConsPat [] (Just name)  = PVar name
    plistToConsPat (p:ps) mr       = PRec "Cons" [("head", p), ("tail", plistToConsPat ps mr)]

-- | Check whether a list of case alternatives is the truthiness-check pattern
-- generated by `if`: 6 alts where all falsy patterns map to IntLit 0
-- and the wildcard maps to IntLit 1.
isTruthinessCase :: [Alt] -> Bool
isTruthinessCase alts =
  length alts == 6 &&
  all isFalsyAlt (init alts) &&
  case last alts of
    Alt PWild Nothing (IntLit 1) -> True
    _                            -> False
  where
    isFalsyAlt (Alt _ Nothing (IntLit 0)) = True
    isFalsyAlt _                          = False

-- | Match the fold/range pattern in the reduced AST.
-- fold f acc (range start end) appears after reduction as:
--   App (App (App (Name "fold") (Lam acc (Lam iter body))) init)
--       (App (App (App (Name "range_helper") start) end) (Record "Nil" []))
matchFoldRange :: Expr -> Maybe (Text, Text, Expr, Expr, Expr, Expr)
matchFoldRange
  (App (App (App (Name "fold") (Lam accName (Lam iterName body))) initE)
       (App (App (App (Name "range_helper") startE) endE) (Record "Nil" [])))
  = Just (accName, iterName, body, initE, startE, endE)
matchFoldRange _ = Nothing

-- | Match tail-recursive With binding pattern:
--   With (App ... (App (Name funcName) arg1) ... argN) [Binding funcName [] (Lam p1 (Lam p2 ... body))]
-- where all self-calls in body are in tail position.
-- Returns: (param names, initial arg exprs, original body)
matchTailLoop :: Expr -> Maybe (Text, [Text], [Expr], Expr)
matchTailLoop (With callExpr [b])
  | bindDomain b == Value
  , not (null params)
  , let funcName = bindName b
  , Just initArgs <- matchCallChain funcName callExpr
  , length initArgs == length params
  , allTailCalls funcName (length params) lamBody
  = Just (funcName, params, initArgs, lamBody)
  where
    (params, lamBody) = unwrapLams (bindBody b)
matchTailLoop _ = Nothing

-- | Unwrap a chain of Lam constructors into (param names, body)
unwrapLams :: Expr -> ([Text], Expr)
unwrapLams (Lam p body) = let (ps, b) = unwrapLams body in (p:ps, b)
unwrapLams body = ([], body)

-- | Match a chain of App calls: App(App(App(Name funcName, a1), a2), a3) → Just [a1, a2, a3]
matchCallChain :: Text -> Expr -> Maybe [Expr]
matchCallChain funcName expr = go expr []
  where
    go (App f x) args = go f (x : args)
    go (Name n) args | n == funcName = Just args
    go _ _ = Nothing

-- | Check if all occurrences of funcName are in tail position.
allTailCalls :: Text -> Int -> Expr -> Bool
allTailCalls funcName nparams body = tailCheck body
  where
    -- An expression is valid if all self-references are in tail position
    tailCheck (Case scrut alts) =
      noRef scrut && all (\(Alt _ g b) -> maybe True noRef g && tailCheck b) alts
    tailCheck e
      | Just args <- matchCallChain funcName e
      , length args == nparams = all noRef args
    tailCheck (Name n) = n /= funcName
    tailCheck (BinOp _ l r) = noRef l && noRef r
    tailCheck (App f x) = noRef f && noRef x
    tailCheck (Lam _ b) = noRef b
    tailCheck (With b bs) = tailCheck b && all (noRef . bindBody) bs
    tailCheck (Record _ bs) = all (noRef . bindBody) bs
    tailCheck (FieldAccess e _) = noRef e
    tailCheck (Thunk b) = noRef b
    tailCheck (Namespace bs) = all (noRef . bindBody) bs
    tailCheck (ListLit es) = all noRef es
    tailCheck (Quote e) = noRef e
    tailCheck (Splice e) = noRef e
    tailCheck _ = True

    -- No reference to funcName at all
    noRef (Name n) = n /= funcName
    noRef (BinOp _ l r) = noRef l && noRef r
    noRef (App f x) = noRef f && noRef x
    noRef (Lam _ b) = noRef b
    noRef (Case scrut alts) = noRef scrut && all (\(Alt _ g b) -> maybe True noRef g && noRef b) alts
    noRef (With b bs) = noRef b && all (noRef . bindBody) bs
    noRef (Record _ bs) = all (noRef . bindBody) bs
    noRef (FieldAccess e _) = noRef e
    noRef (Thunk b) = noRef b
    noRef (Namespace bs) = all (noRef . bindBody) bs
    noRef (ListLit es) = all noRef es
    noRef (Quote e) = noRef e
    noRef (Splice e) = noRef e
    noRef _ = True

-- | Like exprToC but emits mi_expr_tail_call for tail calls to funcName.
-- In tail position, self-calls become tail_call; in non-tail positions,
-- falls back to normal exprToC (which won't encounter funcName since
-- allTailCalls verified it only appears in tail position).
tailBodyToC :: CGState -> Text -> Int -> Expr -> IO String
tailBodyToC st funcName nparams (Case (Case cond innerAlts) [Alt (PLit (IntLit 0)) Nothing elseBr, Alt PWild Nothing thenBr])
  | isTruthinessCase innerAlts = do
    cc <- exprToC st cond
    tc <- tailBodyToC st funcName nparams thenBr
    ec <- tailBodyToC st funcName nparams elseBr
    pure $ "mi_expr_if(" ++ cc ++ ", " ++ tc ++ ", " ++ ec ++ ")"
tailBodyToC st funcName nparams (Case scrut alts) = do
  sc <- exprToC st scrut
  altCodes <- mapM (tailAltToC st funcName nparams) alts
  pure $ "mi_expr_case(" ++ sc ++ ", " ++ show (length alts) ++ ", " ++
    intercalate ", " altCodes ++ ")"
tailBodyToC st funcName nparams expr
  | Just args <- matchCallChain funcName expr
  , length args == nparams = do
    argCs <- mapM (exprToC st) args
    pure $ "mi_expr_tail_call(" ++ show nparams ++ ", " ++
           intercalate ", " argCs ++ ")"
tailBodyToC st funcName nparams (With body bindings) = do
  bc <- tailBodyToC st funcName nparams body
  bindCodes <- mapM (bindingStructToC st) (filter (not . skipBinding) bindings)
  pure $ "mi_expr_with(" ++ bc ++ ", " ++ show (length bindCodes) ++ ", " ++
    intercalate ", " bindCodes ++ ")"
tailBodyToC st _ _ expr = exprToC st expr

tailAltToC :: CGState -> Text -> Int -> Alt -> IO String
tailAltToC st funcName nparams (Alt pat guard body) = do
  pc <- patToC pat
  bc <- tailBodyToC st funcName nparams body
  gc <- case guard of
    Nothing -> pure "NULL"
    Just g  -> exprToC st g
  pure $ "mi_alt(" ++ pc ++ ", " ++ gc ++ ", " ++ bc ++ ")"

-- ── C runtime preamble ────────────────────────────────────────────

emitPreamble :: Handle -> IO ()
emitPreamble h = hPutStr h runtimeSource

-- | The C runtime shared by both backends (core/runtime/milang_runtime.c),
-- embedded into the compiler binary at build time.
runtimeSource :: String
runtimeSource = $(embedStringFile "runtime/milang_runtime.c")
