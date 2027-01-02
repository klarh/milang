{-# LANGUAGE OverloadedStrings #-}
module Core.NativeCodegen (nativeCodegen, nativeCodegenParts, CParts(..), renderSingle, renderSplit, ffiLibrarySource) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.ByteString as BS
import qualified Data.Set as Set
import qualified Data.Map.Strict as Map
import Data.IORef
import Data.Int (Int64)
import Data.Char (isAlphaNum, ord)
import Data.Bits (xor)
import Numeric (showHex)
import Data.List (intercalate, nub, partition, isPrefixOf, isInfixOf, zip4, foldl')
import Text.Read (readMaybe)
import Control.Monad (when, unless, forM, foldM, foldM_, zipWithM)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Core.Syntax
import Core.CDedup (dedupeC, Item(..), Kind(..), splitItems)
import Core.Builtins (runtimeBuiltins, runtimeDirect)
import Core.CFFI (runtimeSource, runtimeSplit, CGState(..), cfunctionToC, cRetTypeName, cDoubleLit, cSizedBits)
import Core.Reduce (exprFreeVars, isIfCase, substExpr, initOrder)
import System.IO (Handle, hPutStr, hPutStrLn)

-- | Inferred native type for specialized code generation
data NType = NInt | NFloat | NString | NRecord Text | NClosure | NUnknown
  deriving (Show, Eq)

-- | State for native code generation
data NCGState = NCGState
  { ncgNextId   :: IORef Int
  , ncgTopDefs  :: IORef [Text]      -- top-level C function/struct defs (reversed;
                                     -- as text: as Strings, gigabytes)
  , ncgIncludes :: IORef [String]    -- #include directives (reversed)
  , ncgScope    :: Map.Map Text String  -- milang name → C variable name
  , ncgGlobals  :: Set.Set Text        -- names that are static globals (don't capture)
  , ncgSelfNames :: Set.Set Text       -- self-recursive binding names (reconstruct from fn+env)
  , ncgKnownTypes :: Map.Map Text NType -- names with known types at compile time
  , ncgForwardDecls :: Set.Set Text    -- names that are forward-declared but not yet assigned
  , ncgUnboxed    :: Set.Set Text      -- names stored as bare C primitives (int64_t/double), not MiVal
  , ncgEnvPatches :: IORef [(String, String, String)]  -- deferred env patches: (envTypeName, fieldName, valueExpr)
  , ncgTags     :: IORef (Set.Set String) -- interned record tag strings
  , ncgShapes   :: IORef (Map.Map [String] Int) -- static field-name arrays
  , ncgWStructs :: IORef (Set.Set String) -- worker record structs defined so far
  , ncgNoLift :: Bool                  -- compiling a loop liftLoop left in place
  , ncgLocalCode :: [Expr]             -- the block being compiled: its body and bindings
                                       -- (where its functions are called, for their workers)
  , ncgLocalDefs :: Map.Map Text Expr  -- values of the blocks around, by name (their
                                       -- types guessed for a worker's captured names)
  , ncgFlatFns  :: IORef (Map.Map Text (String, Int))  -- milang name → (flatFnCName, arity)
                                       -- (as registered; read for top-level names only)
  , ncgFlatLocal :: Map.Map Text (String, Int) -- local functions with a flat C function,
                                       -- as bound here (a binding of the name hides it)
  , ncgAfterGC :: Bool                 -- for emitBindings: the code after the group
                                       -- may collect (its bindings must be roots)
  , ncgFlatFresh :: Map.Map Text (String, Int) -- the current binding group's, made visible
                                       -- by enterBindings
  , ncgCFuns    :: IORef (Map.Map String String)  -- C function signature → its wrapper's closure
  , ncgClosedFns :: IORef (Map.Map String String) -- a local function capturing nothing
                                       -- (canonical form) → its flat C function
  , ncgCurrentFlatFn :: Maybe Text     -- name of function whose flat body we're compiling
  , ncgDeopt :: Maybe String           -- inside an unboxed int loop: label to jump to on overflow
  , ncgForceCaptures :: Maybe [Text]   -- next Lam: use exactly these captures (a flat fn's env)
  , ncgFlatGroup :: Map.Map Text [Text] -- bindings being emitted that have flat fns -> captures
  , ncgWorkers :: Map.Map Text (String, WSig) -- top-level functions with an unboxed
                                       -- numeric worker: its C name and signature
  , ncgBuiltinAlias :: Map.Map Text Text -- names that are a runtime builtin here
                                       -- (top-level aliases, not shadowed)
  , ncgTail :: Bool                    -- compiling a function body's tail position:
                                       -- a call there may be left pending (mi_tailcall)
  }

newNCGState :: IO NCGState
newNCGState = do
  nid <- newIORef 0
  defs <- newIORef []
  incs <- newIORef []
  patches <- newIORef []
  tags <- newIORef Set.empty
  shapes <- newIORef Map.empty
  wstructs <- newIORef Set.empty
  flatFns <- newIORef Map.empty
  cfuns <- newIORef Map.empty
  closed <- newIORef Map.empty
  pure NCGState
    { ncgNextId = nid
    , ncgTopDefs = defs
    , ncgIncludes = incs
    , ncgScope = Map.empty
    , ncgGlobals = Set.empty
    , ncgSelfNames = Set.empty
    , ncgKnownTypes = Map.empty
    , ncgForwardDecls = Set.empty
    , ncgUnboxed = Set.empty
    , ncgEnvPatches = patches
    , ncgTags = tags
    , ncgShapes = shapes
    , ncgWStructs = wstructs
    , ncgLocalCode = []
    , ncgNoLift = False
    , ncgLocalDefs = Map.empty
    , ncgFlatFns = flatFns
    , ncgCFuns = cfuns
    , ncgClosedFns = closed
    , ncgCurrentFlatFn = Nothing
    , ncgDeopt = Nothing
    , ncgForceCaptures = Nothing
    , ncgFlatGroup = Map.empty
    , ncgWorkers = Map.empty
    , ncgBuiltinAlias = Map.empty
    , ncgFlatLocal = Map.empty
    , ncgFlatFresh = Map.empty
    , ncgAfterGC = True
    , ncgTail = False
    }

freshId :: NCGState -> IO Int
freshId st = do
  n <- readIORef (ncgNextId st)
  writeIORef (ncgNextId st) (n + 1)
  pure n

addTopDef :: NCGState -> String -> IO ()
addTopDef st s = let t = T.pack s in t `seq` modifyIORef' (ncgTopDefs st) (t :)

addInclude :: NCGState -> String -> IO ()
addInclude st s = modifyIORef (ncgIncludes st) (s :)

withScope :: NCGState -> Map.Map Text String -> NCGState
-- (a name bound here shadows a global or builtin alias of the same name: a
-- parameter df has the C name _v_df too, but a closure must capture it)
withScope st extra = st { ncgScope = Map.union extra (ncgScope st)
                         , ncgGlobals = Set.difference (ncgGlobals st) (Map.keysSet extra)
                         , ncgFlatLocal = Map.withoutKeys (ncgFlatLocal st) (Map.keysSet extra)
                         , ncgBuiltinAlias = Map.withoutKeys (ncgBuiltinAlias st) (Map.keysSet extra) }

-- | The scope of a binding group's names (see emitBindings): as withScope,
-- and its functions compiled flat can be called directly.
enterBindings :: NCGState -> Map.Map Text String -> NCGState
enterBindings st sc =
  let st' = withScope st sc
  in st' { ncgFlatLocal = Map.union (Map.restrictKeys (ncgFlatFresh st) (Map.keysSet sc)) (ncgFlatLocal st') }

-- | The flat C function a call of this name can use, if any: a local one
-- bound here, or a top-level one not shadowed.
lookupFlat :: NCGState -> Map.Map Text (String, Int) -> Text -> Maybe (String, Int)
lookupFlat st registered n = case Map.lookup n (ncgFlatLocal st) of
  Just v -> Just v
  Nothing | Set.member n (ncgGlobals st) -> Map.lookup n registered
          | otherwise -> Nothing

-- | A scope binding captured names (a closure's _env->x): each is the same
-- binding as outside, so a flat function the name had there still serves.
keepFlat :: NCGState -> Map.Map Text (String, Int) -> [Text] -> NCGState -> NCGState
keepFlat outer registered names inner =
  inner { ncgFlatLocal = Map.union (Map.fromList [ (n, v) | n <- names, Just v <- [lookupFlat outer registered n] ])
                                   (ncgFlatLocal inner) }

withGlobals :: NCGState -> Set.Set Text -> NCGState
withGlobals st gs = st { ncgGlobals = Set.union gs (ncgGlobals st) }

-- | Get the set of names known to be int (backward compat with isKnownInt/isIntBody)
knownIntSet :: NCGState -> Set.Set Text
knownIntSet st = Map.keysSet $ Map.filter (== NInt) (ncgKnownTypes st)

-- | Intern a record tag, returning the C variable name for the interned string.
internTag :: NCGState -> String -> IO String
internTag st tag = do
  modifyIORef (ncgTags st) (Set.insert tag)
  pure $ "_mi_tag_" ++ sanitizeName (T.pack tag)

-- | Intern a record's field names: the C name of a static array of them,
-- shared by every record of that shape (mi_make_rec_s).
internShape :: NCGState -> [String] -> IO String
internShape st names = do
  m <- readIORef (ncgShapes st)
  k <- case Map.lookup names m of
    Just k -> pure k
    Nothing -> do
      let k = Map.size m
      writeIORef (ncgShapes st) (Map.insert names k m)
      pure k
  pure ("_mi_names_" ++ show k)

-- | Emit static tag string declarations for all interned tags, and the
-- static field-name arrays.
emitTagDecls :: NCGState -> IO [String]
emitTagDecls st = do
  tags <- readIORef (ncgTags st)
  shapes <- readIORef (ncgShapes st)
  pure $ [ "static const char " ++ "_mi_tag_" ++ sanitizeName (T.pack t) ++ "[] = " ++ cStringLit t ++ ";"
         | t <- Set.toList tags ]
      ++ [ "static const char *_mi_names_" ++ show k ++ "[] = {" ++ intercalate ", " (map cStringLit ns) ++ "};"
         | (ns, k) <- Map.toList shapes ]

-- | Get the set of names known to be float
knownFloatSet :: NCGState -> Set.Set Text
knownFloatSet st = Map.keysSet $ Map.filter (== NFloat) (ncgKnownTypes st)

-- | Infer the compile-time type of an expression from its structure.
-- NInt means "statically known to be a small MI_INT (int64) at runtime" and
-- NFloat means "known to be MI_FLOAT (double)": code relying on these reads
-- .as.i / .as.f directly, so they must be sound.  Results of + - * / on ints
-- may be promoted to bignums on overflow, so they are not NInt.
inferType :: NCGState -> Expr -> NType
inferType _  (IntLit n)
  | n >= toInteger (minBound :: Int64) && n <= toInteger (maxBound :: Int64) = NInt
  | otherwise = NUnknown
inferType _  (SizedInt {}) = NUnknown  -- MI_SIZED_INT, not MI_INT
inferType _  (FloatLit _)  = NFloat
inferType _  (SizedFloat _ w) | w == 64 = NFloat
inferType _  (SizedFloat {}) = NUnknown  -- MI_FLOAT32
inferType _  (StringLit _) = NString
inferType _  (Lam _ _)     = NClosure
-- (an extended operator on numbers is the primitive: see opOrView)
inferType st e@(App _ _)
  | Just (op, _, l, r) <- opOrView e
  , inferType st l `elem` [NInt, NFloat], inferType st r `elem` [NInt, NFloat]
  = inferType st (BinOp op l r)
inferType st (Name n)      = Map.findWithDefault NUnknown n (ncgKnownTypes st)
-- (each operand's type is found once: asking again in each guard took time
-- exponential in the depth of nested arithmetic)
inferType st (BinOp op l r)
  | op `elem` ["==", "/=", "<", ">", "<=", ">="] = NInt  -- comparisons always return 0/1
  | op == "%"
  , lt == NInt, rt == NInt = NInt
  | op `elem` ["+", "-", "*", "/"]
  , lt == NFloat || rt == NFloat = NFloat
  | op == "+" , lt == NString || rt == NString = NString
  where lt = inferType st l
        rt = inferType st r
inferType _  (Record tag _) = NRecord tag
inferType st (FieldAccess e _) = case inferType st e of
  NRecord _ -> NUnknown  -- fields could be any type
  _         -> NUnknown
inferType st (Case _ alts) = case alts of
  -- If all alt bodies have the same type, the case has that type
  (Alt _ _ body : rest)
    | let bt = inferType st body
    , bt /= NUnknown
    , all (\(Alt _ _ b) -> inferType st b == bt) rest -> bt
  _ -> NUnknown
inferType st (With body _) = inferType st body
inferType _ _ = NUnknown

-- | Add type knowledge for a name
withKnownType :: NCGState -> Text -> NType -> NCGState
withKnownType st name typ = st { ncgKnownTypes = Map.insert name typ (ncgKnownTypes st) }

-- | Add type knowledge for multiple names
withKnownTypes :: NCGState -> [(Text, NType)] -> NCGState
withKnownTypes st pairs = st { ncgKnownTypes = Map.union (Map.fromList pairs) (ncgKnownTypes st) }

-- | Sanitize a milang name for use as a C identifier
sanitizeName :: Text -> String
sanitizeName t = case T.unpack t of
  [] -> "_empty"
  s  -> let name = concatMap sanitizeChar s
        in if name `Set.member` cReservedWords then "_mi_" ++ name else name
  where
    -- (one name for each: _ is __, and any other character not a letter
    -- or digit _<its code>_, so - is not _, nor x' x_q)
    sanitizeChar c
      | c >= 'a' && c <= 'z' = [c]
      | c >= 'A' && c <= 'Z' = [c]
      | c >= '0' && c <= '9' = [c]
      | c == '_' = "__"
      | otherwise = "_" ++ show (fromEnum c) ++ "_"

-- | C reserved words that cannot be used as identifiers
cReservedWords :: Set.Set String
cReservedWords = Set.fromList
  [ "auto", "break", "case", "char", "const", "continue", "default", "do"
  , "double", "else", "enum", "extern", "float", "for", "goto", "if", "int"
  , "long", "register", "return", "short", "signed", "sizeof", "static"
  , "struct", "switch", "typedef", "union", "unsigned", "void", "volatile"
  , "while", "inline", "restrict", "_Bool", "_Complex", "_Imaginary"
  ]

-- | Make a C variable name from a milang name
cVarName :: Text -> String
cVarName n = "_v_" ++ sanitizeName n

-- | A C string literal holding the UTF-8 bytes of a string.  Control and
-- non-ASCII bytes are written as 3-digit octal escapes, which (unlike \x)
-- never swallow a following digit and don't depend on the file encoding.
cStringLit :: String -> String
cStringLit s = "\"" ++ concatMap esc (BS.unpack (TE.encodeUtf8 (T.pack s))) ++ "\""
  where
    esc 34 = "\\\""
    esc 92 = "\\\\"
    esc b | b < 32 || b >= 127 = '\\' : octal3 (fromIntegral b)
          | otherwise = [toEnum (fromIntegral b)]
    octal3 :: Int -> String
    octal3 n = [digit (n `div` 64), digit ((n `div` 8) `mod` 8), digit (n `mod` 8)]
    digit d = toEnum (fromEnum '0' + d)

-- ── Native Expression Code Generation ──────────────────────────────

-- | Generate a C expression that directly computes a MiVal (no expr trees).
-- | Compile an expression. In a function body's tail position (ncgTail)
-- only conditionals, let-blocks and calls keep the flag, for their own tail
-- parts; everything else (arguments, scrutinees, bindings, ...) is compiled
-- as a non-tail expression.
nExprToC :: NCGState -> Expr -> IO String
nExprToC st e
  | not (ncgTail st) = nExprToC0 st e
  | otherwise = case e of
      App _ _ -> nExprToC0 st e
      Case _ _ -> nExprToC0 st e
      With _ _ | Nothing <- matchNativeTailLoop e -> nExprToC0 st e
      _ -> nExprToC0 (noTail st) e

noTail :: NCGState -> NCGState
noTail st = st { ncgTail = False }

nExprToC0 :: NCGState -> Expr -> IO String
nExprToC0 _ (IntLit n)
  | n > 9223372036854775807 || n < (-9223372036854775808) =
    pure $ "mi_sized_big(mi_bn_from_str(" ++ cStringLit (show n) ++ "), 1)"
  | otherwise = pure $ "mi_int(" ++ cIntLit n ++ ")"

nExprToC0 _ (FloatLit d) = pure $ "mi_float(" ++ cDoubleLit d ++ ")"

nExprToC0 _ (SizedInt n w s)
  | w == 0 && (n > 9223372036854775807 || n < (-9223372036854775808)) =
    pure $ "mi_sized_big(mi_bn_from_str(" ++ cStringLit (show n) ++ "), " ++ showBool s ++ ")"
  | otherwise = pure $ "mi_sized_int(" ++ cSizedBits n ++ ", " ++ show w ++ ", " ++ showBool s ++ ")"
  where showBool True = "1"; showBool False = "0"

nExprToC0 _ (SizedFloat d w)
  | w == 32 = pure $ "(MiVal){.type = MI_FLOAT32, .as.f32 = (float)" ++ cDoubleLit d ++ "}"
  | otherwise = pure $ "mi_float(" ++ cDoubleLit d ++ ")"

-- (with its length, since a string may contain NUL bytes)
nExprToC0 _ (StringLit s) =
  pure $ "mi_stringn(" ++ cStringLit (T.unpack s) ++ ", " ++ show (BS.length (TE.encodeUtf8 s)) ++ ")"

nExprToC0 st (Name n) =
  case Map.lookup n (ncgScope st) of
    Just cname
      -- Unboxed TCO variable: wrap back to MiVal
      | Set.member n (ncgUnboxed st) ->
        case Map.findWithDefault NUnknown n (ncgKnownTypes st) of
          NFloat -> pure $ "mi_float(" ++ cname ++ ")"
          NInt   -> pure $ "mi_int(" ++ cname ++ ")"
          _      -> pure cname
      | otherwise -> pure cname
    Nothing
      -- Auto-constructor for capitalized names (Just, Cons, etc.)
      | not (T.null n) && let c = T.head n in c >= 'A' && c <= 'Z' ->
        pure $ "mi_auto_ctor(" ++ cStringLit (T.unpack n) ++ ")"
      -- (reflect left to run time: in a function that was not inlined)
      | n `elem` ["reflect", "reflectWith"] ->
        pure "(mi_error(NULL, \"reflect needs a function known at compile time (a function defined by name, as at the top level, not a value computed at run time)\"), mi_int(0))"
      | otherwise ->
        -- Variable not in scope — should have been captured.
        -- Emit a runtime error for debugging.
        pure $ "(mi_error(NULL, \"native codegen: unbound variable: " ++ T.unpack n ++ "\"), mi_int(0))"

-- Builtin: emit a direct reference to the C builtin function,
-- bypassing scope lookup so module-level shadows don't intercept.
nExprToC0 st (Builtin n) =
  case Map.lookup n nativeBuiltinCExprs of
    Just cexpr -> pure cexpr
    Nothing    -> nExprToC st (Name n)  -- fallback for non-native builtins

-- An extended operator that leaves numbers to the primitive (opOrView):
-- the primitive when the operands are known numbers, otherwise checked
nExprToC0 st e@(App _ _)
  | Just (op, g, l, r) <- opOrView e = do
    let num t = t `elem` [NInt, NFloat]
        lt = inferType st l
        rt = inferType st r
    if num lt && num rt
      then nExprToC0 st (BinOp op l r)
      else do
        lc <- nExprToC st l
        rc <- nExprToC st r
        gc <- nExprToC st g
        oid <- freshId st
        let a = "_oa_" ++ show oid
            b = "_ob_" ++ show oid
            res = "_or_" ++ show oid
            isNum v = "(" ++ v ++ ".type == MI_INT || " ++ v ++ ".type == MI_FLOAT || "
                      ++ v ++ ".type == MI_FLOAT32 || " ++ v ++ ".type == MI_SIZED_INT)"
            -- (roots only where a collection may happen: computing the
            -- right operand, and the call of the extension)
            -- (a name is read after the right operand, as its variable is
            -- rooted already)
            lName = case l of
              Name _ -> True
              _ -> False
            gcR = mayTriggerGC r && not lName
            operands
              | lName = "MiVal " ++ b ++ " = " ++ rc ++ "; MiVal " ++ a ++ " = " ++ lc ++ "; "
              | otherwise = "MiVal " ++ a ++ " = " ++ lc ++ "; "
                  ++ (if gcR then "mi_gc_root_push(&" ++ a ++ "); " else "")
                  ++ "MiVal " ++ b ++ " = " ++ rc ++ "; "
                  ++ (if gcR then "mi_gc_root_count--; " else "")
        pure $ "({ " ++ operands
            ++ "MiVal " ++ res ++ "; "
            ++ "if (__builtin_expect(" ++ intercalate " && " ([isNum a | not (num lt)] ++ [isNum b | not (num rt)]) ++ ", 1)) "
            ++ res ++ " = " ++ nativeBinopT lt rt op a b ++ "; "
            ++ "else { mi_gc_root_push(&" ++ a ++ "); mi_gc_root_push(&" ++ b ++ "); "
            ++ "MiVal " ++ res ++ "_g = " ++ gc ++ "; "
            ++ res ++ " = mi_apply(mi_apply(" ++ res ++ "_g, " ++ a ++ "), " ++ b ++ "); "
            ++ "mi_gc_root_count -= 2; } "
            ++ res ++ "; })"
nExprToC0 st (BinOp op l r)
  | isBuiltinOp op = do
    let lt = inferType st l
        rt = inferType st r
    -- When both operands are known MI_INT, comparisons need no type check.
    -- (Arithmetic still goes through nativeBinop for overflow/zero checks.)
    if lt == NInt && rt == NInt && op `elem` ["==","/=","<",">","<=",">="]
      then do
        lc <- nExprToC st l
        rc <- nExprToC st r
        pure $ "mi_int((" ++ lc ++ ").as.i " ++ intCOp op ++ " (" ++ rc ++ ").as.i)"
      -- At least one float operand, both numeric: direct float arithmetic/comparison
      else if (lt == NFloat || rt == NFloat)
              && lt `elem` [NFloat, NInt] && rt `elem` [NFloat, NInt]
              && op `elem` ["+","-","*","/","==","/=","<",">","<=",">="]
      then do
        lc <- safeExprToFloat st l lt
        rc <- safeExprToFloat st r rt
        if op `elem` ["==","/=","<",">","<=",">="]
          then pure $ "mi_int((" ++ lc ++ ") " ++ floatCOp op ++ " (" ++ rc ++ "))"
          else pure $ "mi_float(" ++ floatArith op lc rc ++ ")"
      else if mayTriggerGC l || mayTriggerGC r
      then do
        -- (operands that may collect are computed first: see seqArgs)
        lc <- nExprToC st l
        rc <- nExprToC st r
        seqArgs st [l, r] [lc, rc] $ \vs -> case vs of
          [lv, rv] -> nativeBinopT lt rt op lv rv
          _ -> error "seqArgs: two operands"
      else do
        lc <- nExprToC st l
        rc <- nExprToC st r
        pure $ nativeBinopT lt rt op lc rc
  | otherwise = do
    -- Custom operator: treat as function application
    fc <- nExprToC st (Name op)
    lc <- nExprToC st l
    rc <- nExprToC st r
    if mayTriggerGC l || mayTriggerGC r
      then do
        -- Sequentialize: evaluate both operands, root them, then apply.
        -- The inner mi_apply returns a closure (nenv-allocated) but rc
        -- could be arena-allocated and needs protection during the call.
        lid <- freshId st
        rid <- freshId st
        let lv = "_bo_" ++ show lid
            rv = "_bo_" ++ show rid
        pure $ "({ MiVal " ++ lv ++ " = " ++ lc ++ "; " ++
               "mi_gc_root_push(&" ++ lv ++ "); " ++
               "MiVal " ++ rv ++ " = " ++ rc ++ "; " ++
               "MiVal _bor = mi_apply(mi_apply(" ++ fc ++ ", " ++ lv ++ "), " ++ rv ++ "); " ++
               "mi_gc_root_count--; _bor; })"
      else
        pure $ "mi_apply(mi_apply(" ++ fc ++ ", " ++ lc ++ "), " ++ rc ++ ")"

-- Closure inlining: App (Lam param body) arg → let-bind instead of mi_apply
nExprToC0 st (App (Lam param body) x) = do
  let realName = lamParamName param
      cvar = cVarName realName
  xc <- nExprToC (noTail st) x
  let xType = inferType st x
      st' = withScope st (Map.singleton realName cvar)
      st'' = if xType /= NUnknown then withKnownType st' realName xType else st'
  bodyC <- nExprToC st'' body
  -- Root the parameter like regular Lam functions do, so GC triggered
  -- during body evaluation doesn't collect the parameter's arena data
  if mayTriggerGC body
    then do
      sid <- freshId st
      let sv = "_sr_" ++ show sid
      pure $ "({ MiVal " ++ cvar ++ " = " ++ xc ++ "; " ++
             "int " ++ sv ++ " = mi_gc_root_count; " ++
             "mi_gc_root_push(&" ++ cvar ++ "); " ++
             "MiVal _res_" ++ show sid ++ " = " ++ bodyC ++ "; " ++
             "mi_gc_root_count = " ++ sv ++ "; _res_" ++ show sid ++ "; })"
    else
      pure $ "({ MiVal " ++ cvar ++ " = " ++ xc ++ "; " ++ bodyC ++ "; })"

nExprToC0 st (App f x) = do
  -- Check for saturated call to a flat function
  let fullExpr = App f x
  flatFns <- readIORef (ncgFlatFns st)
  case matchSaturatedCall fullExpr of
    Just (name, args)
      | Just (flatFnName, arity) <- lookupFlat st flatFns name
      , length args == arity -> do
        argCs <- mapM (nExprToC (noTail st)) args
        -- (a flat function may leave a tail call pending: made here unless
        -- this call is itself in tail position)
        let resolve c = if ncgTail st then c else "mi_resolve(" ++ c ++ ")"
        let envExpr = if ncgCurrentFlatFn st == Just name
              then "_env_raw"  -- self-call inside flat function
              else case Map.lookup name (ncgScope st) of
                Just scopeExpr -> scopeExpr ++ ".as.native.env"
                Nothing -> "NULL"
        seqArgs st args argCs $ \vs ->
          resolve (flatFnName ++ "(" ++ intercalate ", " (vs ++ [envExpr]) ++ ")")
    _ | Just (b, args) <- builtinCall st fullExpr
      , Just (arity, cfn) <- Map.lookup b directBuiltins
      , length args == arity -> do
        argCs <- mapM (nExprToC (noTail st)) args
        seqArgs st args argCs $ \vs ->
          cfn ++ "(" ++ intercalate ", " (vs ++ ["NULL" | arity == 1 && not ("mi_call_" `isPrefixOf` cfn)]) ++ ")"
    _ -> do
      fc <- nExprToC (noTail st) f
      xc <- nExprToC (noTail st) x
      let applyFn = if ncgTail st then "mi_tailcall" else "mi_apply"
      -- Sequentialize mi_apply when either arg might trigger GC,
      -- to prevent C's unspecified evaluation order from leaving
      -- arena-allocated intermediate results unrooted during GC
      seqArgs st [f, x] [fc, xc] $ \[fv, xv] -> applyFn ++ "(" ++ fv ++ ", " ++ xv ++ ")"

nExprToC0 st (Lam param body) = do
  cid <- freshId st
  let realName = lamParamName param
      fvs = Set.toList $ Set.delete realName $ Set.delete param (exprFreeVars body)
      -- A name is "effectively global" only if its scope value IS the global var name
      -- (i.e., it hasn't been shadowed by a local/pattern binding)
      isEffectiveGlobal fv = Set.member fv (ncgGlobals st) &&
        Map.lookup fv (ncgScope st) == Just (cVarName fv)
      -- Filter to only variables actually in scope AND not effectively-global AND not self-names
      capturedFvs = case ncgForceCaptures st of
        Just caps -> caps
        Nothing -> filter (\fv -> Map.member fv (ncgScope st) &&
                                   not (isEffectiveGlobal fv) &&
                                   not (Set.member fv (ncgSelfNames st))) fvs
      -- Self-referencing names that need reconstruction
      selfFvs = filter (\fv -> Set.member fv (ncgSelfNames st)) fvs
      fnName = "_nfn_" ++ show cid
      envTypeName = "_nenv_" ++ show cid

  registered <- readIORef (ncgFlatFns st)
  let selfFlat = [ (sn, v) | sn <- selfFvs ++ capturedFvs, Just v <- [lookupFlat st registered sn] ]
  if null capturedFvs
    then do
      -- No captures: just emit a function, return mi_native(fn)
      let selfBindings = concatMap (\sn ->
            "  MiVal " ++ cVarName sn ++ " = mi_native_env(" ++ fnName ++ ", _env_raw);\n")
            selfFvs
          innerScope = Map.fromList $
            (param, "_arg") : [(realName, "_arg") | realName /= param] ++
            [(sn, cVarName sn) | sn <- selfFvs]
          -- Clear self-names and forward-decls so inner lambdas capture normally
          scoped = withScope st innerScope
          bodyScope = scoped
            { ncgSelfNames = Set.difference (ncgSelfNames st) (Set.fromList selfFvs)
            , ncgForwardDecls = Set.empty, ncgForceCaptures = Nothing, ncgTail = True
              -- (the function itself, rebuilt here, and the names captured
              -- are the same bindings: their flat functions still serve)
            , ncgFlatLocal = Map.union (Map.fromList selfFlat) (ncgFlatLocal scoped)
            , ncgGlobals = Set.union (ncgGlobals scoped)
                             (Set.intersection (Set.fromList selfFvs) (ncgGlobals st)) }
      bodyC <- nExprToC bodyScope body
      addTopDef st $ unlines
        [ "static MiVal " ++ fnName ++ "(MiVal _arg, void *_env_raw) {"
        , if null selfFvs then "  (void)_env_raw;" else selfBindings
        , "  int _sr = mi_gc_root_count;"
        , "  mi_gc_root_push(&_arg);"
        , "  MiVal _res = " ++ bodyC ++ ";"
        , "  mi_gc_root_count = _sr;"
        , "  return _res;"
        , "}"
        , ""
        ]
      pure $ "mi_native(" ++ fnName ++ ")"
    else do
      -- Has captures: emit env struct + function, return mi_native_env_n(fn, env, N)
      let nCaptures = length capturedFvs
      addTopDef st $ unlines
        [ "typedef struct {"
        , unlines [ "  MiVal " ++ cVarName fv ++ ";" | fv <- capturedFvs ]
        , "} " ++ envTypeName ++ ";"
        , ""
        ]
      let selfBindings = concatMap (\sn ->
            "  MiVal " ++ cVarName sn ++ " = mi_native_env_n(" ++ fnName ++ ", _env_raw, " ++ show nCaptures ++ ");\n")
            selfFvs
          innerScope = Map.fromList $
            (param, "_arg") :
            [(realName, "_arg") | realName /= param] ++
            [ (fv, "_env->" ++ cVarName fv) | fv <- capturedFvs ] ++
            [(sn, cVarName sn) | sn <- selfFvs]
          -- Clear self-names and forward-decls so inner lambdas capture normally
          scoped = withScope st innerScope
          bodyScope = scoped
            { ncgSelfNames = Set.difference (ncgSelfNames st) (Set.fromList selfFvs)
            , ncgForwardDecls = Set.empty, ncgForceCaptures = Nothing, ncgTail = True
              -- (the function itself, rebuilt here, and the names captured
              -- are the same bindings: their flat functions still serve)
            , ncgFlatLocal = Map.union (Map.fromList selfFlat) (ncgFlatLocal scoped)
            , ncgGlobals = Set.union (ncgGlobals scoped)
                             (Set.intersection (Set.fromList selfFvs) (ncgGlobals st)) }
      bodyC <- nExprToC bodyScope body
      addTopDef st $ unlines
        [ "static MiVal " ++ fnName ++ "(MiVal _arg, void *_env_raw) {"
        , "  " ++ envTypeName ++ " *_env = (" ++ envTypeName ++ " *)_env_raw;"
        , if null selfFvs then "" else selfBindings
        , "  int _sr = mi_gc_root_count;"
        , "  mi_gc_root_push(&_arg);"
        , "  MiVal _res = " ++ bodyC ++ ";"
        , "  mi_gc_root_count = _sr;"
        , "  return _res;"
        , "}"
        , ""
        ]
      -- Emit code to allocate and fill env struct (heap-allocated via mi_nenv_alloc)
      let deferredFvs = filter (\fv -> Set.member fv (ncgForwardDecls st)) capturedFvs
          immediateFvs = filter (\fv -> not (Set.member fv (ncgForwardDecls st))) capturedFvs
      if null deferredFvs
        then do
          -- No deferred captures: emit inline as before
          let envAlloc = "({ " ++ envTypeName ++ " *_e = mi_nenv_alloc(sizeof(" ++ envTypeName ++ ")); " ++
                concatMap (\fv -> "_e->" ++ cVarName fv ++ " = " ++
                           maybe (cVarName fv) id (Map.lookup fv (ncgScope st)) ++ "; ")
                  capturedFvs ++
                "mi_native_env_n(" ++ fnName ++ ", _e, " ++ show nCaptures ++ "); })"
          pure envAlloc
        else do
          -- Some captures are forward-declared: skip them inline, record patches
          let envAlloc = "({ " ++ envTypeName ++ " *_e = mi_nenv_alloc(sizeof(" ++ envTypeName ++ ")); " ++
                concatMap (\fv -> "_e->" ++ cVarName fv ++ " = " ++
                           maybe (cVarName fv) id (Map.lookup fv (ncgScope st)) ++ "; ")
                  immediateFvs ++
                "mi_native_env_n(" ++ fnName ++ ", _e, " ++ show nCaptures ++ "); })"
              -- Backpatch via MiVal's env pointer: ((envType *)cvar.as.native.env)->field = value;
              patches = map (\fv ->
                let val = maybe (cVarName fv) id (Map.lookup fv (ncgScope st))
                in (envTypeName, cVarName fv, val))
                deferredFvs
          modifyIORef (ncgEnvPatches st) (patches ++)
          pure envAlloc

-- A long list (often one the compiler built, such as a table folded at
-- compile time) is built by a loop over static data, or one statement per
-- element: as nested expressions, each element one level deeper, the C
-- compiler takes seconds over a few thousand of them.
nExprToC0 st e@(Record "Cons" _)
  | Just (elems, end) <- consChain e, length elems >= longListMin = longListToC st elems end
nExprToC0 st (ListLit es)
  | length es >= longListMin = longListToC st es (Record "Nil" [])

nExprToC0 st (Record tag bindings) = do
  let runtimeBs = filter (not . skipBinding) bindings
  tagVar <- internTag st (T.unpack tag)
  if null runtimeBs
    then pure $ "mi_make_rec(" ++ tagVar ++ ", 0, NULL, NULL)"
    else do
      let n = length runtimeBs
      fieldExprs <- forM runtimeBs $ \b -> do
        val <- nExprToC st (bindBody b)
        pure (T.unpack (bindName b), val)
      namesArr <- internShape st (map fst fieldExprs)
      seqArgs st (map bindBody runtimeBs) (map snd fieldExprs) $ \vs ->
        "mi_make_rec_s(" ++ tagVar ++ ", " ++ show n ++ ", " ++ namesArr ++
        ", (MiVal[]){" ++ intercalate ", " vs ++ "})"

nExprToC0 st (FieldAccess e field) = do
  ec <- nExprToC st e
  pure $ "mi_struct_field(" ++ ec ++ ", " ++ cStringLit (T.unpack field) ++ ")"

nExprToC0 st (With body bindings)
  -- Tail-recursive loop: generated by Optimize.hs wrapTailRecBindings.
  -- Pattern: With (App...(Name "_f_loop") args...) [Binding "_f_loop" (Lam ...)]
  | Just lp <- matchNativeTailLoop (With body bindings)
  , not (ncgNoLift st) = do
    lifted <- liftLoop st lp
    case lifted of
      Just c -> pure c
      Nothing -> nExprToC0 st { ncgNoLift = True } (With body bindings)
  | Just (loopName, params, initArgs, loopBody) <- matchNativeTailLoop (With body bindings) = do
    cid <- freshId st
    let label = "_tco_" ++ show cid
        paramVars = [label ++ "_" ++ show i | i <- [0::Int .. length params - 1]]
        initVars = [label ++ "_in" ++ show i | i <- [0::Int .. length params - 1]]
        resultVar = "_tco_res_" ++ show cid
        loopScope = Map.fromList (zip params paramVars)
        bodyScope = withScope st loopScope
        nparams = length params
        -- Check if this loop can be fully unboxed (int64_t / double variables)
        paramSet = Set.fromList params
        -- (an unboxed loop's operands are numbers: an extended operator in
        -- it is the primitive, see opOrView)
        numBody = opOrToBinOp loopBody
        bodyIsInt = isIntBody paramSet loopName nparams numBody
        bodyIsFloat = not bodyIsInt &&
                      isFloatBody paramSet loopName nparams numBody
        arenaMarkVar = label ++ "_am"
        -- Evaluate the initial arguments into rooted MiVal variables (rooted
        -- interleaved so a later init arg can't collect an earlier one).
        evalInits = do
          initCs <- mapM (nExprToC st) initArgs
          pure $ concat [ "MiVal " ++ iv ++ " = " ++ ic ++ "; mi_gc_root_push(&" ++ iv ++ "); "
                        | (iv, ic) <- zip initVars initCs ]
        popInits = "mi_gc_root_count -= " ++ show nparams ++ "; "
    if bodyIsInt || bodyIsFloat
      then do
        -- Unboxed loop, guarded at runtime: it only runs while every loop
        -- variable is a plain MI_INT (resp. MI_FLOAT).  Otherwise -- or, for
        -- int loops, when a value stops fitting in int64 -- the current
        -- values are re-boxed and the generic MiVal loop takes over, so
        -- results always match the unoptimized semantics.
        initDecls <- evalInits
        let (cty, tyTag, field, boxFn) = if bodyIsInt
              then ("int64_t", "MI_INT", "i", "mi_int")
              else ("double", "MI_FLOAT", "f", "mi_float")
            deopt = label ++ "_deopt"
            done = label ++ "_done"
            guardC = intercalate " && " [iv ++ ".type == " ++ tyTag | iv <- initVars]
            unboxDecls = concat [ cty ++ " " ++ pv ++ " = " ++ iv ++ ".as." ++ field ++ "; "
                                | (pv, iv) <- zip paramVars initVars ]
            rebox = concat [ iv ++ " = " ++ boxFn ++ "(" ++ pv ++ "); "
                           | (pv, iv) <- zip paramVars initVars ]
            pTypes = [(p, if bodyIsInt then NInt else NFloat) | p <- params]
            unboxedScope = (withKnownTypes bodyScope pTypes)
              { ncgUnboxed = Set.union paramSet (ncgUnboxed bodyScope)
              , ncgDeopt = if bodyIsInt then Just deopt else ncgDeopt bodyScope }
        bodyC <- if bodyIsInt
          then nTailBodyToIntC unboxedScope loopName nparams paramVars label numBody
          else nTailBodyToFloatC unboxedScope loopName nparams paramVars label numBody
        genericC <- genericLoop (map (const NUnknown) params) initVars
        pure $ "({ " ++ initDecls ++ "MiVal " ++ resultVar ++ "; " ++
               "if (" ++ guardC ++ ") { " ++ unboxDecls ++
               "MiArenaMark " ++ arenaMarkVar ++ " = mi_arena_mark(); " ++
               label ++ ": " ++ cancelCheck ++ resultVar ++ " = " ++ bodyC ++ "; " ++
               "goto " ++ done ++ "; " ++
               (if bodyIsInt then deopt ++ ": " ++ rebox else "") ++
               "} " ++
               resultVar ++ " = " ++ genericC ++ "; " ++
               done ++ ": " ++ popInits ++ resultVar ++ "; })"
      else do
        initCs <- mapM (nExprToC st) initArgs
        genericLoop (map (inferType st) initArgs) initCs
  where
    -- Standard MiVal loop.  A parameter's known type is propagated only if
    -- every tail call preserves it, not just the initial argument.
    genericLoop initTypes initCs = do
      Just (loopName, params, _, loopBody) <- pure (matchNativeTailLoop (With body bindings))
      gid <- freshId st
      let glabel = "_tco_" ++ show gid
          gParamVars = [glabel ++ "_" ++ show i | i <- [0::Int .. length params - 1]]
          gResultVar = "_tco_res_" ++ show gid
          gScope = withScope st (Map.fromList (zip params gParamVars))
          paramTypes = stableParamTypes gScope loopName params loopBody initTypes
          typedScope = withKnownTypes gScope [(p, t) | (p, t) <- paramTypes, t /= NUnknown]
          gMark = glabel ++ "_am"
      bodyC <- nTailBodyToC typedScope loopName (length params) gParamVars glabel loopBody
      -- Interleave init declarations with GC root registration so that
      -- evaluating a later init arg can't collect an earlier arg's arena data
      let initDecls = concat [ "MiVal " ++ pv ++ " = " ++ ic ++ "; " ++
                               "mi_gc_root_push(&" ++ pv ++ "); "
                             | (pv, ic) <- zip gParamVars initCs ]
          -- Each iteration starts from the root count after the loop
          -- variables, so roots pushed by an iteration that ends in a tail
          -- call (rooted case scrutinees, ...) don't accumulate.
          rcVar = glabel ++ "_rc"
          rootPop = "mi_gc_root_count = " ++ rcVar ++ " - " ++ show (length gParamVars) ++ "; "
          gcCheck = "mi_gc_root_count = " ++ rcVar ++ "; if (mi_arena_total > mi_arena_gc_next) mi_gc_collect_arena(); " ++ cancelCheck
      pure $ "({ " ++ initDecls ++ "int " ++ rcVar ++ " = mi_gc_root_count; MiVal " ++ gResultVar ++ "; " ++
             "MiArenaMark " ++ gMark ++ " = mi_arena_mark(); " ++
             glabel ++ ": " ++ gcCheck ++ gResultVar ++ " = " ++ bodyC ++ "; " ++
             rootPop ++ gResultVar ++ "; })"

nExprToC0 st (With body bindings) = do
  let runtimeBs = filter (not . skipBinding) bindings
  if null runtimeBs
    then nExprToC st body
    else do
      -- Use GCC statement expression: ({ MiVal v1 = ...; ...; body; })
      (bindDecls, newScope, typedSt) <- emitBindings (withLocal body runtimeBs (noTail st)) { ncgAfterGC = mayCollect st body } runtimeBs
      let bodyScope = (enterBindings typedSt newScope) { ncgTail = ncgTail st }
      bodyC <- nExprToC bodyScope body
      -- Save/restore root count so With binding roots don't accumulate in loops
      let nBindings = length runtimeBs
      if nBindings > 0 && any ("mi_gc_root_push" `isInfixOf`) bindDecls
        then do
          wid <- freshId st
          let sv = "_wr_" ++ show wid
          pure $ "({ int " ++ sv ++ " = mi_gc_root_count; " ++
                 concat bindDecls ++ "MiVal _wv_" ++ show wid ++ " = " ++ bodyC ++ "; " ++
                 "mi_gc_root_count = " ++ sv ++ "; _wv_" ++ show wid ++ "; })"
        else
          pure $ "({ " ++ concat bindDecls ++ bodyC ++ "; })"

nExprToC0 st (Case (Name n) alts)
  | not (Map.member n (ncgScope st))
  , not (Set.member n (ncgGlobals st))
  , not (T.null n), let c = T.head n, c >= 'a' && c <= 'z' =
    -- Case with free scrutinee variable acts as a lambda
    nExprToC st (Lam n (Case (Name n) alts))
nExprToC0 st (Case scrut alts)
  | Just plan <- byteCase st scrut alts = byteCaseToC st nExprToC plan
nExprToC0 st (Case scrut alts) = do
  -- Detect the truthiness check pattern and emit efficient code
  case matchTruthiness scrut alts of
    Just (cond, thenBr, elseBr) -> do
      condC <- emitCondCheck (noTail st) cond
      thenC <- nExprToC st thenBr
      elseC <- nExprToC st elseBr
      pure $ "(" ++ condC ++ " ? " ++ thenC ++ " : " ++ elseC ++ ")"
    Nothing -> do
      sc <- nExprToC (noTail st) scrut
      cid <- freshId st
      let scrutVar = "_cs_" ++ show cid
      altCodes <- mapM (nAltToC st scrutVar) alts
      -- the scrutinee may be a lazy value (e.g. the tail of `Cons x ~rest`).
      -- Pattern fields are read from it lazily, so when an alternative can
      -- reach a GC (which moves values) it must be a GC root.
      if any (\(Alt _ g b) -> mayTriggerGC b || maybe False mayTriggerGC g) alts
        then pure $ "({ MiVal " ++ scrutVar ++ " = mi_whnf(" ++ sc ++ "); " ++
             "int " ++ scrutVar ++ "_rc = mi_gc_root_count; mi_gc_root_push(&" ++ scrutVar ++ "); " ++
             "MiVal " ++ scrutVar ++ "_v = " ++ buildTernaryChain altCodes ++ "; " ++
             "mi_gc_root_count = " ++ scrutVar ++ "_rc; " ++ scrutVar ++ "_v; })"
        else pure $ "({ MiVal " ++ scrutVar ++ " = mi_whnf(" ++ sc ++ "); " ++
             buildTernaryChain altCodes ++ "; })"

nExprToC0 st (Thunk body) = do
  -- A thunk is an MI_THUNK: a native function (and its captured
  -- variables) that mi_force calls to compute the value.
  cid <- freshId st
  let fvs = Set.toList (exprFreeVars body)
      isEffGlobal fv = Set.member fv (ncgGlobals st) &&
        Map.lookup fv (ncgScope st) == Just (cVarName fv)
      capturedFvs = filter (\fv -> Map.member fv (ncgScope st) &&
                                   not (isEffGlobal fv)) fvs
      fnName = "_nthunk_" ++ show cid
      envTypeName = "_ntenv_" ++ show cid

  if null capturedFvs
    then do
      bodyC <- nExprToC st body
      addTopDef st $ unlines
        [ "static MiVal " ++ fnName ++ "(MiVal _arg, void *_env_raw) {"
        , "  (void)_arg; (void)_env_raw;"
        , "  return " ++ bodyC ++ ";"
        , "}"
        , ""
        ]
      pure $ "((MiVal){.type = MI_THUNK, .as.native = {" ++ fnName ++ ", NULL, 0}})"
    else do
      registered <- readIORef (ncgFlatFns st)
      let innerScope = Map.fromList [(fv, "_env->" ++ cVarName fv) | fv <- capturedFvs]
          bodyScope = keepFlat st registered capturedFvs (withScope st innerScope)
      bodyC <- nExprToC bodyScope body
      addTopDef st $ unlines $
        [ "typedef struct {"
        ] ++ ["  MiVal " ++ cVarName fv ++ ";" | fv <- capturedFvs] ++
        [ "} " ++ envTypeName ++ ";"
        , ""
        , "static MiVal " ++ fnName ++ "(MiVal _arg, void *_env_raw) {"
        , "  (void)_arg;"
        , "  " ++ envTypeName ++ " *_env = (" ++ envTypeName ++ "*)_env_raw;"
        , "  return " ++ bodyC ++ ";"
        , "}"
        , ""
        ]
      -- Allocate env, populate captures, create the MI_THUNK
      let nCaptures = length capturedFvs
      pure $ "({ " ++ envTypeName ++ " *_te = mi_nenv_alloc(sizeof(" ++ envTypeName ++ ")); " ++
             concatMap (\fv ->
               "_te->" ++ cVarName fv ++ " = " ++
               maybe (cVarName fv) id (Map.lookup fv (ncgScope st)) ++ "; ") capturedFvs ++
             "(MiVal){.type = MI_THUNK, .as.native = {" ++ fnName ++ ", _te, " ++ show nCaptures ++ "}}; })"

nExprToC0 st (ListLit es) = nExprToC st (listLitToCons es)
  where
    listLitToCons [] = Record "Nil" []
    listLitToCons (x:xs) = Record "Cons" [mkBind "head" x, mkBind "tail" (listLitToCons xs)]
    mkBind n e = Binding { bindName = n, bindDomain = Value, bindParams = []
                         , bindBody = e, bindPos = Nothing }

nExprToC0 _ (Error msg) =
  pure $ "(mi_error(NULL, " ++ cStringLit (T.unpack msg) ++ "), mi_int(0))"

nExprToC0 _ (Import path) =
  pure $ "mi_int(0) /* unresolved import: " ++ T.unpack path ++ " */"

nExprToC0 st (Quote e) = nExprToC st e
nExprToC0 st (Splice e) = nExprToC st e

nExprToC0 st (CFunction hdr cname retTy paramTys stdImport) = do
  -- Reuse the standard codegen's FFI machinery (cfunctionToC).
  -- It generates mi_native(fn) closures with curried wrappers — exactly what we need.
  let hdrStr = T.unpack hdr
      inc = if stdImport then "<" ++ hdrStr ++ ">" else show hdrStr
  when (not (T.null hdr)) $
    addInclude st ("#include " ++ inc)
  let usesWchar t = case t of { CPtr name -> name == "wchar_t"; _ -> False }
  when (usesWchar retTy || any usesWchar paramTys) $
    addInclude st "#include <wchar.h>"
  -- One wrapper per C function and signature, however many places use it
  -- (a module's C calls are inlined at every use)
  let key = show (hdr, cname, retTy, paramTys)
  known <- Map.lookup key <$> readIORef (ncgCFuns st)
  case known of
    Just closure -> pure closure
    Nothing -> do
      -- Handle struct accessor pattern: __acc:StructType:field.path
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
      let cgSt = CGState (ncgNextId st) (ncgTopDefs st) (ncgIncludes st)
      closure <- cfunctionToC cgSt actualCName retTy paramTys
      modifyIORef (ncgCFuns st) (Map.insert key closure)
      pure closure

nExprToC0 st (Namespace bindings) = do
  -- Nested namespace: like With but without a distinct body
  let runtimeBs = filter (not . skipBinding) bindings
      -- The "body" is the last binding's name, or a record of all bindings
  (bindDecls, newScope, _) <- emitBindings st { ncgAfterGC = False } runtimeBs
  -- Return a record containing all the namespace's bindings
  -- (not the compiler's copies of the prelude's, _S<n>_truthy)
  let shown = [ b | b <- runtimeBs, stripShadowPrefix (bindName b) == bindName b ]
      n = length shown
      namesArr = "(const char*[]){" ++ intercalate ", " [cStringLit (T.unpack (bindName b)) | b <- shown] ++ "}"
      fieldsArr = "(MiVal[]){" ++ intercalate ", " [maybe "mi_int(0)" id (Map.lookup (bindName b) newScope) | b <- shown] ++ "}"
  modTag <- internTag st "_module_"
  -- (the bindings' roots end with the block: the record holds their values)
  wid <- freshId st
  let sv = "_nr_" ++ show wid
  pure $ "({ int " ++ sv ++ " = mi_gc_root_count; " ++ concat bindDecls ++
         "MiVal " ++ sv ++ "_v = mi_make_rec(" ++ modTag ++ ", " ++ show n ++ ", " ++ namesArr ++ ", " ++ fieldsArr ++ "); " ++
         "mi_gc_root_count = " ++ sv ++ "; " ++ sv ++ "_v; })"

-- | At the head of a loop: a cancelled task stops here (world.task.cancel)
cancelCheck :: String
cancelCheck = "MI_CANCEL_LOOP(); "

-- ── Pattern Matching ───────────────────────────────────────────────

-- | Generate a condition + body pair for one case alternative
nAltToC :: NCGState -> String -> Alt -> IO (String, String)
nAltToC st scrutVar (Alt pat guard body) = do
  (cond, bindings) <- patternToC (noTail st) scrutVar pat
  let newScope = Map.fromList [(T.pack k, v) | (k, v) <- bindings]
      bodyScope = withScope st newScope
  bodyC <- nExprToC bodyScope body
  -- Handle guard if present
  case guard of
    Nothing -> pure (cond, bodyC)
    Just g -> do
      guardC <- nExprToC (noTail bodyScope) g
      pure ("(" ++ cond ++ " && mi_truthy(" ++ guardC ++ "))", bodyC)

-- | Generate a tag match condition. Uses pointer comparison first (fast path
-- for records created by native codegen), with strcmp fallback for records
-- created by runtime helpers like mi_cons.
tagMatchCond :: String -> String -> String
tagMatchCond scrutVar tagVar =
  scrutVar ++ ".type == MI_RECORD && (" ++ scrutVar ++ ".as.rec.tag == " ++ tagVar ++
  " || (" ++ scrutVar ++ ".as.rec.tag[0] == " ++ tagVar ++ "[0] && strcmp(" ++ scrutVar ++ ".as.rec.tag, " ++ tagVar ++ ") == 0))"

-- | Convert a pattern to a C condition expression + list of variable bindings.
-- Uses interned tags for pointer comparison instead of strcmp.
patternToC :: NCGState -> String -> Pat -> IO (String, [(String, String)])
patternToC _ _ PWild = pure ("1", [])
patternToC _ scrutVar (PVar v) = pure ("1", [(T.unpack v, scrutVar)])
-- An integer pattern matches any integer value (plain or sized) equal to it.
patternToC _ scrutVar (PLit (IntLit n))
  | n >= -9223372036854775808 && n <= 9223372036854775807 =
      let lit = cSizedBits n
      in pure ("((" ++ scrutVar ++ ".type == MI_INT && " ++ scrutVar ++ ".as.i == " ++ lit ++ ") || (" ++
               scrutVar ++ ".type == MI_SIZED_INT && !" ++ scrutVar ++ ".as.sized.is_big && " ++
               scrutVar ++ ".as.sized.i == " ++ lit ++ "))", [])
  | otherwise =
      pure ("mi_vals_equal(" ++ scrutVar ++ ", mi_sized_big(mi_bn_from_str(\"" ++ show n ++ "\"), 1))", [])
-- Strings compare by length and bytes (they may contain NUL).
patternToC _ scrutVar (PLit (StringLit s)) =
  let n = BS.length (TE.encodeUtf8 s)
  in pure ("(" ++ scrutVar ++ ".type == MI_STRING && " ++ scrutVar ++ ".as.str.len == " ++ show n ++
           " && memcmp(" ++ scrutVar ++ ".as.str.data, " ++ cStringLit (T.unpack s) ++ ", " ++ show n ++ ") == 0)", [])
patternToC _ scrutVar (PLit (FloatLit d)) =
  pure ("((" ++ scrutVar ++ ".type == MI_FLOAT && " ++ scrutVar ++ ".as.f == " ++ cDoubleLit d ++ ") || (" ++
        scrutVar ++ ".type == MI_FLOAT32 && (double)" ++ scrutVar ++ ".as.f32 == " ++ cDoubleLit d ++ "))", [])
patternToC _ _ (PLit _) = pure ("0 /* unsupported literal pattern */", [])
patternToC st scrutVar (PRec tag fieldPats) = do
  tagVar <- internTag st (T.unpack tag)
  -- (True matches 1 and False 0 too: comparisons give 1 or 0)
  let boolInt = if null fieldPats then lookup tag [("True", "1"), ("False", "0")] else Nothing
      tagCond = case boolInt of
        Just n -> "(" ++ tagMatchCond scrutVar tagVar ++ " || mi_bool_int_is(" ++ scrutVar ++ ", " ++ n ++ "))"
        Nothing -> tagMatchCond scrutVar tagVar
  results <- mapM (\(name, subPat) ->
      -- Positional fields (_0, _1, ...) use index-based access;
      -- named fields use mi_struct_field for order-independent matching
      let fieldExpr = case T.stripPrefix "_" name >>= (readMaybe . T.unpack :: T.Text -> Maybe Int) of
            Just idx -> scrutVar ++ ".as.rec.fields[" ++ show idx ++ "]"
            Nothing -> "mi_struct_field(" ++ scrutVar ++ ", " ++ cStringLit (T.unpack name) ++ ")"
      in patternToC st fieldExpr subPat
    ) fieldPats
  -- A named field the record may lack is checked for first (a pattern naming
  -- a field the value has not got does not match, as in the interpreter); the
  -- prelude's constructors have known fields, and one they lack never matches.
  let named = [ name | (name, _) <- fieldPats
              , (T.stripPrefix "_" name >>= (readMaybe . T.unpack :: T.Text -> Maybe Int)) == Nothing ]
      known = lookup tag [("Ok", ["value"]), ("Err", ["msg"]), ("Just", ["val"]), ("Cons", ["head", "tail"])]
      hasConds = case known of
        Just fs | all (`elem` fs) named -> []
                | otherwise -> ["0"]
        Nothing -> [ "mi_has_field(" ++ scrutVar ++ ", " ++ cStringLit (T.unpack n) ++ ")" | n <- named ]
      (fieldConds, fieldBinds) = unzip results
      conds = hasConds ++ fieldConds
      allCond = if null conds
        then tagCond
        else "(" ++ tagCond ++ " && " ++ intercalate " && " conds ++ ")"
  pure (allCond, concat fieldBinds)

patternToC st scrutVar (PList pats mRest) = do
  consTag <- internTag st "Cons"
  nilTag <- internTag st "Nil"
  let go sv [] Nothing = pure ("(" ++ tagMatchCond sv nilTag ++ ")", [])
      go sv [] (Just rest) = pure ("1", [(T.unpack rest, sv)])
      go sv (p:ps) mR = do
        let headExpr = sv ++ ".as.rec.fields[0]"
            tailExpr = sv ++ ".as.rec.fields[1]"
            consCond = tagMatchCond sv consTag
        (headCond, headBinds) <- patternToC st headExpr p
        (restCond, restBinds) <- go tailExpr ps mR
        pure ("(" ++ consCond ++ " && " ++ headCond ++ " && " ++ restCond ++ ")",
            headBinds ++ restBinds)
  go scrutVar pats mRest

-- | Build a ternary chain from condition/body pairs
buildTernaryChain :: [(String, String)] -> String
buildTernaryChain [] = "(mi_error(NULL, \"match: no matching pattern\"), mi_int(0))"
-- (the last alternative still has to match, unless it always does)
buildTernaryChain [("1", body)] = body
buildTernaryChain ((cond, body) : rest) =
  "(" ++ cond ++ ") ? " ++ body ++ " : " ++ buildTernaryChain rest

-- ── Truthiness Pattern Detection ───────────────────────────────────

-- | Detect the double-Case `if` pattern from the prelude:
--   Case (truthinessCheck cond) [Alt (PLit 0) Nothing elseBr, Alt PWild Nothing thenBr]
-- where truthinessCheck = Case cond [False→0, Nil→0, Nothing→0, 0→0, ""→0, _→1]
--
-- Returns (condition, thenBranch, elseBranch) for direct emission.
matchTruthiness :: Expr -> [Alt] -> Maybe (Expr, Expr, Expr)
matchTruthiness = isIfCase

-- | Emit a truthiness check for a condition expression.
-- Uses type inference to select the most efficient check:
-- - Known int: direct .as.i (skip mi_truthy)
-- - Comparison op: result is always int, use .as.i
-- - Known record: tag-based check (skip mi_truthy switch)
-- - Unknown: fall back to mi_truthy()
emitCondCheck :: NCGState -> Expr -> IO String
emitCondCheck st cond = case inferType st cond of
  NInt -> do
    c <- nExprToC st cond
    pure $ "(" ++ c ++ ").as.i"
  NRecord tag -> do
    -- Known record tag — truthiness is compile-time known
    pure $ if tag `elem` ["False", "Nil", "Nothing"] then "0" else "1"
  _ -> do
    c <- nExprToC st cond
    pure $ "mi_truthy(" ++ c ++ ")"

-- ── Native Binary Operations ───────────────────────────────────────

-- | Emit optimized inline C for binary operations.
-- Instead of calling mi_binop (string dispatch + type checks),
-- emit direct C with fast-path for int operands.
-- | nativeBinop, given what is known of the operands' types: with an operand
-- known not to be an int there is no int fast path to try, and an operand
-- known to be an int needs no check.
nativeBinopT :: NType -> NType -> Text -> String -> String -> String
nativeBinopT lt rt op lc rc
  | notInt lt || notInt rt = "mi_binop(" ++ cStringLit (T.unpack op) ++ ", " ++ lc ++ ", " ++ rc ++ ")"
  | otherwise = nativeBinopG (lt == NInt) (rt == NInt) op lc rc
  where
    notInt t = t `elem` [NFloat, NString, NClosure] || case t of NRecord _ -> True; _ -> False

nativeBinop :: Text -> String -> String -> String
nativeBinop = nativeBinopG False False

nativeBinopG :: Bool -> Bool -> Text -> String -> String -> String
nativeBinopG aInt bInt op lc rc = case op of
  "+"  -> intFastOverflow "add" lc rc
  "-"  -> intFastOverflow "sub" lc rc
  "*"  -> intFastOverflow "mul" lc rc
  "/"  -> intFastDiv "/" lc rc
  "%"  -> intFastDiv "%" lc rc
  "==" -> intFastCmp "==" lc rc
  "/=" -> intFastCmp "!=" lc rc
  "<"  -> intFastCmp "<" lc rc
  ">"  -> intFastCmp ">" lc rc
  "<=" -> intFastCmp "<=" lc rc
  ">=" -> intFastCmp ">=" lc rc
  -- Cons, logical ops, and others: fall through to mi_binop
  _    -> "mi_binop(" ++ cStringLit (T.unpack op) ++ ", " ++ lc ++ ", " ++ rc ++ ")"
  where
    guard = (if aInt then "" else "_a.type == MI_INT && ") ++ (if bInt then "" else "_b.type == MI_INT && ")
    -- Fast path: if both operands are MI_INT, do the op directly.
    -- Uses statement expression to avoid evaluating operands twice.
    -- + - *: on int64 overflow, defer to mi_binop which promotes to bignum.
    intFastOverflow bop a b =
      "({ MiVal _a = " ++ a ++ ", _b = " ++ b ++ "; int64_t _r; " ++
      guard ++ "!__builtin_" ++ bop ++ "_overflow(_a.as.i, _b.as.i, &_r) ? " ++
      "mi_int(_r) : " ++
      "mi_binop(" ++ cStringLit (T.unpack op) ++ ", _a, _b); })"
    -- / %: divisor 0 (error) and -1 (INT64_MIN overflow) go through mi_binop.
    intFastDiv cop a b =
      "({ MiVal _a = " ++ a ++ ", _b = " ++ b ++ "; " ++
      guard ++ "_b.as.i != 0 && _b.as.i != -1 ? " ++
      "mi_int(_a.as.i " ++ cop ++ " _b.as.i) : " ++
      "mi_binop(" ++ cStringLit (T.unpack op) ++ ", _a, _b); })"
    intFastCmp cop a b =
      "({ MiVal _a = " ++ a ++ ", _b = " ++ b ++ "; " ++
      (if aInt && bInt then "mi_int(_a.as.i " ++ cop ++ " _b.as.i); })"
       else take (length guard - 4) guard ++ " ? " ++
            "mi_int(_a.as.i " ++ cop ++ " _b.as.i) : " ++
            "mi_binop(" ++ cStringLit (T.unpack op) ++ ", _a, _b); })")

-- | Check if an expression is already in WHNF (no thunk forcing needed).
-- Values produced by these expressions can never be thunks (MI_THUNK).
isNativeWHNF :: Expr -> Bool
isNativeWHNF (IntLit _) = True
isNativeWHNF (FloatLit _) = True
isNativeWHNF (SizedInt {}) = True
isNativeWHNF (SizedFloat {}) = True
isNativeWHNF (StringLit _) = True
isNativeWHNF (Record _ _) = True
isNativeWHNF (Lam _ _) = True
isNativeWHNF (BinOp _ _ _) = True
isNativeWHNF (CFunction {}) = True
isNativeWHNF (Error _) = True
isNativeWHNF _ = False

-- ── Multi-arg Flat Function Optimization ──────────────────────────

-- | Unwrap a chain of Lam constructors into (paramNames, innerBody).
unwrapLams :: Expr -> ([Text], Expr)
unwrapLams (Lam p body) = let (ps, b) = unwrapLams body in (lamParamName p : ps, b)
unwrapLams body = ([], body)

-- | Match a saturated call: App(App(Name f, a1), a2) → Just (f, [a1, a2]).
-- Returns Nothing for non-Name bases or empty arg lists.
-- | Check if an expression might trigger GC when evaluated.
-- Used to decide whether mi_apply arguments need sequentialization.
mayTriggerGC :: Expr -> Bool
mayTriggerGC (App _ _) = True
mayTriggerGC (Case _ _) = True
mayTriggerGC (With _ _) = True
mayTriggerGC (Lam _ _) = True  -- allocates nenv
mayTriggerGC (ListLit (_:_)) = True
mayTriggerGC (BinOp op l r) = not (isBuiltinOp op) || mayTriggerGC l || mayTriggerGC r
mayTriggerGC (Record _ bs) = any (mayTriggerGC . bindBody) bs
mayTriggerGC _ = False

matchSaturatedCall :: Expr -> Maybe (Text, [Expr])
matchSaturatedCall expr = go expr []
  where
    go (App f x) args = go f (x : args)
    go (Name n) args | not (null args) = Just (n, args)
    go _ _ = Nothing

-- | Generate a flat (multi-arg) C function for a multi-arg binding.
-- The flat function takes all params as C function args instead of currying.
-- Self-recursive tail calls become goto loops.
emitFlatFn :: NCGState -> Bool -> Text -> [Text] -> Expr -> IO [Text]
emitFlatFn st topLevel name allParams innerBody = do
  -- A local function that captures nothing (only its parameters, itself and
  -- globals) compiles to the same C wherever it appears, and inlining
  -- makes many copies of some (each use of std's drop brings its loop):
  -- the first one's C function serves them all.
  let fvs0 = exprFreeVars innerBody
      ps0 = Set.fromList allParams
      closed = not topLevel && all (\fv -> Set.member fv ps0 || fv == name ||
                                           (Set.member fv (ncgGlobals st) &&
                                            Map.lookup fv (ncgScope st) == Just (cVarName fv))
                                           || not (Map.member fv (ncgScope st))) (Set.toList fvs0)
      canon = foldr (\(p, i) e -> substExpr p (Name (T.pack ("\0p" ++ show i))) e)
                    (substExpr name (Name "\0self") innerBody) (zip allParams [0 :: Int ..])
      key = show (length allParams) ++ ":" ++ show canon
  cached <- if closed then Map.lookup key <$> readIORef (ncgClosedFns st) else pure Nothing
  case cached of
    Just fname -> do
      modifyIORef (ncgFlatFns st) (Map.insert name (fname, length allParams))
      pure []
    Nothing -> emitFlatFnNew st topLevel name allParams innerBody (if closed then Just key else Nothing)

emitFlatFnNew :: NCGState -> Bool -> Text -> [Text] -> Expr -> Maybe String -> IO [Text]
emitFlatFnNew st topLevel name allParams innerBody cacheKey = do
  cid <- freshId st
  let flatFnName = "_nfn_flat_" ++ show cid
      label = flatFnName ++ "_top"
      paramCVars = map cVarName allParams

      -- Compute captures: free vars of innerBody that are not params,
      -- are in scope, and are not effective globals
      bodyFvs = exprFreeVars innerBody
      paramSet = Set.fromList allParams
      isEffectiveGlobal fv = Set.member fv (ncgGlobals st) &&
        Map.lookup fv (ncgScope st) == Just (cVarName fv)
      capturedNames = filter (\fv ->
        not (Set.member fv paramSet) &&
        Map.member fv (ncgScope st) &&
        not (isEffectiveGlobal fv) &&
        fv /= name) -- exclude self-reference
        (Set.toList bodyFvs)

  -- Register flat function BEFORE compiling body (for self-call detection)
  modifyIORef (ncgFlatFns st) (Map.insert name (flatFnName, length allParams))
  mapM_ (\k -> modifyIORef (ncgClosedFns st) (Map.insert k flatFnName)) cacheKey

  -- Build scope for body: params as local vars, captures from env
  registered <- readIORef (ncgFlatFns st)
  let paramScope = Map.fromList (zip allParams paramCVars)
      captureScope = if null capturedNames then Map.empty
                     else Map.fromList [(fv, "_env->" ++ cVarName fv) | fv <- capturedNames]
      scoped = keepFlat st registered (filter (`notElem` allParams) capturedNames)
                 (withScope st (Map.union paramScope captureScope))
      bodyScope = scoped
        { ncgSelfNames = Set.empty  -- self-calls use flat fn, not mi_native_env
        , ncgForwardDecls = Set.empty
        , ncgCurrentFlatFn = Just name
        , ncgFlatLocal = if name `elem` allParams then ncgFlatLocal scoped
                         else Map.insert name (flatFnName, length allParams) (ncgFlatLocal scoped)
        }

  -- Generate env type for captures (if any)
  let envTypeName = flatFnName ++ "_env"
  when (not (null capturedNames)) $
    addTopDef st $ unlines
      [ "typedef struct {"
      , unlines ["  MiVal " ++ cVarName fv ++ ";" | fv <- capturedNames]
      , "} " ++ envTypeName ++ ";"
      , ""
      ]

  -- Check if body is self-recursive
  -- (the loop is only needed for a self-call in tail position: fib n calls
  -- itself twice but never as its result, and needs no loop setup)
  let isSelfRec = Set.member name bodyFvs && hasSelfTailCall name (length allParams) innerBody

  -- Emit forward declaration so thunks generated during body compilation
  -- can reference this flat function (they're emitted before the definition)
  let paramDecls = intercalate ", " ["MiVal " ++ cv | cv <- paramCVars]
  addTopDef st $ "static MiVal " ++ flatFnName ++ "(" ++ paramDecls ++ ", void *_env_raw);\n"

  -- Compile body with tail call support if self-recursive
  bodyC <- if isSelfRec
    then nTailBodyToC bodyScope name (length allParams) paramCVars label innerBody
    else nExprToC bodyScope { ncgTail = True } innerBody

  -- An unboxed copy of a numeric function, tried first (see emitWorker).
  -- A top-level function's was planned with the others (planWorkers); a
  -- local one may call itself and top-level workers.
  let outerWorkers = Map.filterWithKey (\n _ -> isEffectiveGlobal n) (ncgWorkers st)
  workerGuard <- case (topLevel, Map.lookup name (ncgWorkers st)) of
    (True, Just (wname, _)) ->
      emitWorker st wname name allParams paramCVars (ncgWorkers st) (opOrToBinOp innerBody)
    (False, _) -> do
      -- (the names it captures are passed to the worker first, the same at
      -- each of its calls of itself; their types are guessed from their
      -- values in the blocks around, the parameters' from the calls in the
      -- block it is in)
      let caps = capturedNames
          wparams = caps ++ allParams
          withCaps = addCapArgs name (length allParams) caps
          outerSig f = case Map.lookup f outerWorkers of
            Just (_, sg) -> Just sg
            Nothing -> builtinKey st f >>= builtinWSig
          capEnv = guessNames st outerSig caps
          code = [ withCaps c | c <- ncgLocalCode st, not (Set.member name (shadowsIn c)) ]
          wbody = withCaps (opOrToBinOp innerBody)
      mine <- if any (\c -> Map.findWithDefault WBot c capEnv == WBot) caps then pure Map.empty
              else planWorkers st outerWorkers [(name, wparams, wbody)] capEnv code
      case Map.lookup name mine of
        Just (wname, _) -> emitWorker st wname name wparams
                             ([ "_env->" ++ cVarName c | c <- caps ] ++ paramCVars)
                             (Map.union mine outerWorkers) wbody
        Nothing -> pure ""
    _ -> pure ""

  -- Emit flat function
  let envSetup = if null capturedNames
        then "  (void)_env_raw;\n"
        else "  " ++ envTypeName ++ " *_env = (" ++ envTypeName ++ " *)_env_raw;\n"
      labelDecl = if isSelfRec
        then let rootPush = concat [ "  mi_gc_root_push(&" ++ cv ++ ");\n"
                                   | cv <- paramCVars ]
                 gcCheck = "  mi_gc_root_count = " ++ label ++ "_rc;\n  if (mi_arena_total > mi_arena_gc_next) mi_gc_collect_arena();\n  MI_CANCEL_LOOP();\n"
             in rootPush ++ "  int " ++ label ++ "_rc = mi_gc_root_count;\n" ++ "  MiArenaMark " ++ label ++ "_am = mi_arena_mark();\n  " ++ label ++ ":;\n" ++ gcCheck
        else ""
      rootPop = if isSelfRec
        then "  mi_gc_root_count = " ++ label ++ "_rc - " ++ show (length paramCVars) ++ ";\n"
        else ""
  if isSelfRec
    then addTopDef st $ unlines
      [ "static MiVal " ++ flatFnName ++ "(" ++ paramDecls ++ ", void *_env_raw) {"
      , envSetup ++ workerGuard ++ labelDecl ++ "  MiVal _flat_res = " ++ bodyC ++ ";"
      , rootPop ++ "  return _flat_res;"
      , "}"
      , ""
      ]
    else do
      -- Non-self-recursive: register params as GC roots
      let rootSave = "  int _sr = mi_gc_root_count;\n"
          rootPushNR = concat [ "  mi_gc_root_push(&" ++ cv ++ ");\n"
                              | cv <- paramCVars ]
          rootRestore = "  mi_gc_root_count = _sr;\n"
      addTopDef st $ unlines
        [ "static MiVal " ++ flatFnName ++ "(" ++ paramDecls ++ ", void *_env_raw) {"
        , envSetup ++ workerGuard ++ rootSave ++ rootPushNR ++ "  MiVal _flat_res = " ++ bodyC ++ ";"
        , rootRestore ++ "  return _flat_res;"
        , "}"
        , ""
        ]
  pure capturedNames

-- ── Unboxed numeric workers ───────────────────────────────────────
--
-- A function whose body only does arithmetic on integers and floats, tests
-- them, and calls itself or other such functions (fib, gcd, mandelbrot's
-- iteration, ...) also gets a copy over plain int64_t / double values: no
-- MiVal boxes, GC roots or arena. Each parameter and the result has one of
-- the two types (a signature); the boxed function calls the worker when
-- every argument has its parameter's type. When an integer stops fitting
-- in an int64 (or a division would fail, or no case alternative matches)
-- the worker sets mi_int_fail and returns; the boxed function then
-- evaluates the call itself, which gives the program's own result
-- (bignums, the error). Such a body is pure, so that has no other effect.
-- After one failure the function stops trying its worker, so a program
-- that needs bignums does not keep redoing work.
--
-- Parameter types are guessed from the arguments at the calls the compiler
-- sees (an unknown one is taken to be an integer): a wrong guess only means
-- the guard sends calls to the boxed code. Workers call each other directly,
-- so those calls must match the callee's signature exactly.

-- | A worker value's type; WBot: not known yet (a call whose callee's
-- result is still being worked out), compatible with any. WRec: a record
-- of such values, or one of several (a tagged union: Just or Nothing, a
-- shape's variants): its variants in order of tag, each with its fields in
-- order. A C struct passed by value (with a tag when there are several
-- variants): no MiVal, fields array or arena either.
data WT = WInt | WFloat | WBot | WRec [WVariant]
        | WNum -- (a builtin's parameter: any number)
  deriving (Eq, Show)

type WVariant = (Text, [(Text, WT)])

type WSig = ([WT], WT)

-- | The type of values of either type (Nothing: none). Records of several
-- tags make a union; one past eight variants or records nested four deep
-- is not made (a list built in a loop would otherwise grow a level each
-- round).
joinWT :: WT -> WT -> Maybe WT
joinWT WBot t = Just t
joinWT t WBot = Just t
joinWT (WRec vs) (WRec ws) = do
  let tags = Set.toAscList (Set.fromList (map fst vs ++ map fst ws))
  us <- mapM (\t -> case (lookup t vs, lookup t ws) of
                 (Just fs, Just gs)
                   | map fst fs == map fst gs ->
                       (,) t . zip (map fst fs) <$> zipWithM joinWT (map snd fs) (map snd gs)
                   | otherwise -> Nothing
                 (Just fs, Nothing) -> Just (t, fs)
                 (Nothing, Just gs) -> Just (t, gs)
                 (Nothing, Nothing) -> Nothing) tags
  wLimit (WRec us)
joinWT a b = if a == b then Just a else Nothing

wLimit :: WT -> Maybe WT
wLimit t = if wDepth t > 4 || wWidth t > 8 then Nothing else Just t
  where
    wDepth (WRec vs) = 1 + maximum (0 : [wDepth ft | (_, fs) <- vs, (_, ft) <- fs])
    wDepth _ = 0 :: Int
    wWidth (WRec vs) = maximum (length vs : [wWidth ft | (_, fs) <- vs, (_, ft) <- fs])
    wWidth _ = 0 :: Int

-- | Whether an argument of type a fits a parameter of type p (as far as is
-- known)
wFits :: WT -> WT -> Bool
wFits a WNum = wScalar a
wFits a p = isJust (joinWT a p)

-- | The runtime builtins a worker computes itself, with their signatures:
-- on numbers, with the builtin's results (floor of a float too large for
-- an Int, or nan, makes the worker give up: the boxed code has the bignum
-- or the error)
builtinWSig :: Text -> Maybe WSig
builtinWSig b = case b of
  "float" -> Just ([WNum], WFloat)
  "floor" -> Just ([WNum], WInt)
  "ceil" -> Just ([WNum], WInt)
  "round" -> Just ([WNum], WInt)
  "bitAnd" -> Just ([WInt, WInt], WInt)
  "bitOr" -> Just ([WInt, WInt], WInt)
  "bitXor" -> Just ([WInt, WInt], WInt)
  "_fmath1" -> Just ([WInt, WNum], WFloat)
  "_fmath2" -> Just ([WInt, WNum, WNum], WFloat)
  _ -> Nothing

-- | The builtin a call's head names, with the builtins in scope by name
-- (as "\0" and the builtin, the name it has in signatures)
builtinKey :: NCGState -> Text -> Maybe Text
builtinKey st f = case T.uncons f of
  Just ('\0', b) -> Just b
  _ -> Map.lookup f (ncgBuiltinAlias st)

-- | A call's head and arguments, a builtin's head named as builtinKey reads
appSpineW :: Expr -> (Expr, [Expr])
appSpineW e = case appSpine e of
  (Builtin b, args) -> (Name (T.cons '\0' b), args)
  r -> r

-- | Whether a value of type a can be used where one of type p is expected
-- (converted, when a has fewer variants)
wSub :: WT -> WT -> Bool
wSub WBot _ = True
wSub _ WBot = True
wSub (WRec vs) (WRec ws) =
  and [ maybe False (\gs -> map fst fs == map fst gs && and (zipWith wSub (map snd fs) (map snd gs))) (lookup t ws)
      | (t, fs) <- vs ]
wSub a b = a == b

-- | A type with nothing unknown in it (WBot anywhere: not yet)
wKnown :: WT -> Bool
wKnown WBot = False
wKnown (WRec vs) = all (all (wKnown . snd) . snd) vs
wKnown _ = True

-- | A number's type (not a record's)
wScalar :: WT -> Bool
wScalar t = case t of
  WRec _ -> False
  _ -> True

-- | A type with what is not known taken to be an integer
wDefault :: WT -> WT
wDefault t = case t of
  WBot -> WInt
  WRec vs -> WRec [ (tg, [ (f, wDefault ft) | (f, ft) <- fs ]) | (tg, fs) <- vs ]
  _ -> t

wCType :: WT -> String
wCType WFloat = "double"
wCType r@(WRec _) = wStructName r
wCType _ = "int64_t"

-- | A record type's C struct: named by its shape (so each program has one
-- struct for each)
wStructName :: WT -> String
wStructName t = "_wrec_" ++ showHex (fnv (show t)) ""
  where fnv = foldl' (\h c -> ((h `xor` fromIntegral (ord c)) * 1099511628211) `mod` (2 ^ (64 :: Int))) (14695981039346656037 :: Integer)

-- | The C member holding field f of variant i
wFieldC :: Int -> Text -> String
wFieldC i f = "v" ++ show i ++ "_" ++ sanitizeName f

-- | A value of the type, for the paths that give up (never used)
wZero :: WT -> String
wZero t@(WRec _) = "(" ++ wCType t ++ "){0}"
wZero t = "(" ++ wCType t ++ ")0"

-- | The C defining a record type's struct (and those of records in it):
-- the struct, a test and conversion from a MiVal record of that shape
-- (_from: 0 when it is not one, a field a thunk or another type), and the
-- MiVal record of a struct (_box); nothing when they were defined already.
-- (Laid out as CDedup's splitItems reads C: a struct's closing line on a
-- line of its own, a function's body on lines of its own.)
wStructDefs :: NCGState -> WT -> IO String
wStructDefs st t@(WRec vs) = do
  done <- Set.member (wStructName t) <$> readIORef (ncgWStructs st)
  if done then pure "" else wStructDefs1 st t vs
wStructDefs _ _ = pure ""

wStructDefs1 :: NCGState -> WT -> [WVariant] -> IO String
wStructDefs1 st t vs = do
  modifyIORef (ncgWStructs st) (Set.insert (wStructName t))
  inner <- concat <$> mapM (wStructDefs st . snd) (concatMap snd vs)
  tagVars <- mapM (internTag st . T.unpack . fst) vs
  shapes <- mapM (\(_, fs) -> if null fs then pure "NULL" else internShape st [T.unpack f | (f, _) <- fs]) vs
  let nm = wStructName t
      tagged = length vs > 1
      members = [ "  " ++ wCType ft ++ " " ++ wFieldC i f ++ ";" | (i, (_, fs)) <- zip [0 ..] vs, (f, ft) <- fs ]
      fromField i k (f, ft) =
        "    { MiVal _f = _v.as.rec.fields[" ++ show k ++ "];" ++
        " if (strcmp(_v.as.rec.names[" ++ show k ++ "], " ++ cStringLit (T.unpack f) ++ ") != 0) return 0;" ++
        (case ft of
           WFloat -> " if (_f.type != MI_FLOAT) return 0; _o->" ++ wFieldC i f ++ " = _f.as.f; }\n"
           WRec _ -> " if (!" ++ wStructName ft ++ "_from(_f, &_o->" ++ wFieldC i f ++ ")) return 0; }\n"
           _ -> " if (_f.type != MI_INT) return 0; _o->" ++ wFieldC i f ++ " = _f.as.i; }\n")
      fromVariant (i, ((_, fs), tv)) =
        "  if (strcmp(_v.as.rec.tag, " ++ tv ++ ") == 0) {\n" ++
        "    if (_v.as.rec.nfields != " ++ show (length fs) ++ ") return 0;\n" ++
        (if tagged then "    _o->tag = " ++ show i ++ ";\n" else "") ++
        concat (zipWith (fromField i) [0 :: Int ..] fs) ++ "    return 1;\n  }\n"
      boxField i (f, ft) = case ft of
        WFloat -> "mi_float(_s." ++ wFieldC i f ++ ")"
        WRec _ -> wStructName ft ++ "_box(_s." ++ wFieldC i f ++ ")"
        _ -> "mi_int(_s." ++ wFieldC i f ++ ")"
      boxVariant (i, ((_, fs), tv, sh)) =
        (if tagged then "  if (_s.tag == " ++ show i ++ ") " else "  ") ++
        (if null fs then "return mi_make_rec(" ++ tv ++ ", 0, NULL, NULL);\n"
         else "return mi_make_rec_s(" ++ tv ++ ", " ++ show (length fs) ++ ", " ++ sh ++
              ", (MiVal[]){" ++ intercalate ", " (map (boxField i) fs) ++ "});\n")
  pure $ inner ++ unlines
    ([ "typedef struct {" ] ++
     [ "  int32_t tag;" | tagged ] ++ members ++
     [ "  char _empty;" | not tagged, null members ] ++
     [ "} " ++ nm ++ ";"
     , "static __attribute__((unused)) int " ++ nm ++ "_from(MiVal _v, " ++ nm ++ " *_o) {"
     , "  if (_v.type != MI_RECORD) return 0;"
     , concatMap fromVariant (zip [0 :: Int ..] (zip vs tagVars)) ++ "  return 0;"
     , "}"
     , "static __attribute__((unused)) MiVal " ++ nm ++ "_box(" ++ nm ++ " _s) {"
     , concatMap boxVariant (zip [0 :: Int ..] (zip3 vs tagVars shapes)) ++
       (if tagged then "  return mi_make_rec(" ++ head tagVars ++ ", 0, NULL, NULL);" else "")
     , "}"
     ])

-- | The type of an expression in a worker (Nothing: it can't be in one)
workerType :: (Text -> Maybe WSig) -> Map.Map Text WT -> Expr -> Maybe WT
workerType sig = go
  where
    go _ (IntLit n) | inInt64 n = Just WInt
    go _ (FloatLit _) = Just WFloat
    go env (Name n) = Map.lookup n env
    go env (BinOp op l r) = do
      lt <- go env l
      rt <- go env r
      if wScalar lt && wScalar rt then binopType op lt rt else Nothing
    go env (Record tag bs)
      | let fs = filter (not . skipBinding) bs
      , all (\b -> bindDomain b == Value && null (bindParams b)) fs = do
          fts <- mapM (\b -> (,) (bindName b) <$> go env (bindBody b)) fs
          wLimit (WRec [(tag, fts)])
    go env (FieldAccess e f) = do
      t <- go env e
      case t of
        WRec [(_, fs)] -> lookup f fs
        -- (a field of a call whose result is still being worked out)
        WBot -> Just WBot
        _ -> Nothing
    go env (Case scrut alts)
      | Just (c, t, e) <- matchTruthiness scrut alts = do
          ct <- go env c
          if ct == WFloat || not (wScalar ct) then Nothing else do
            tt <- go env t
            et <- go env e
            joinWT tt et
      | otherwise = do
          st <- go env scrut
          case st of
            WRec _ -> do
              -- (alternatives that cannot match are left out)
              arms <- mapM (\(Alt pat g b) -> do
                        m <- patTypes st pat
                        case m of
                          Nothing -> Just Nothing
                          Just binds -> do
                            let env' = foldr (uncurry Map.insert) env binds
                            case g of
                              Nothing -> pure ()
                              Just ge -> do
                                gt <- go env' ge
                                if gt == WInt || gt == WBot then pure () else Nothing
                            Just <$> go env' b) alts
              case [t | Just t <- arms] of
                [] -> Nothing
                ts -> foldM joinWT WBot ts
            -- (a call whose result is still being worked out: what the
            -- patterns bind is not known yet either)
            WBot | any (\(Alt p _ _) -> isRecPat p) alts -> do
              ts <- mapM (\(Alt pat _ b) -> go (foldr (\v -> Map.insert v WBot) env (patVars pat)) b) alts
              foldM joinWT WBot ts
            _ | st == WFloat || null alts || not (all simpleAlt alts) -> Nothing
              | otherwise -> do
                  ts <- mapM (\(Alt _ _ b) -> go env b) alts
                  foldM joinWT WBot ts
    go env e
      | Just lp@(ln, ps, _, lb) <- matchNativeTailLoop e = do
          its <- loopVarTypes sig env lp
          let env' = foldr (uncurry Map.insert) (Map.delete ln env) (zip ps its)
              sig' f = if f == ln then Just (its, WBot) else sig f
          workerType sig' env' lb
    go env (With body bs) = do
      env' <- foldM bind env (filter (not . skipBinding) bs)
      go env' body
    go env e
      | (Name f, args@(_ : _)) <- appSpineW e, not (Map.member f env)
      , Just (pts, rt) <- sig f, length args == length pts = do
          ats <- mapM (go env) args
          if and (zipWith wFits ats pts)
            then Just rt else Nothing
    go _ _ = Nothing
    bind env b
      | bindDomain b == Value, null (bindParams b) = do
          t <- go env (bindBody b)
          Just (Map.insert (bindName b) t env)
      | otherwise = Nothing
    isRecPat p = case p of
      PRec _ _ -> True
      _ -> False
    patVars p = case p of
      PVar v -> [v]
      PRec _ fps -> concatMap (patVars . snd) fps
      _ -> []
    simpleAlt (Alt (PLit (IntLit _)) Nothing _) = True
    simpleAlt (Alt PWild Nothing _) = True
    simpleAlt _ = False

-- | The types of a loop's variables: what it starts with, joined with what
-- it passes to itself (a variable starting as Nothing may become Just),
-- until they settle
loopVarTypes :: (Text -> Maybe WSig) -> Map.Map Text WT -> (Text, [Text], [Expr], Expr) -> Maybe [WT]
loopVarTypes sig env (ln, ps, inits, lb) = do
  its0 <- mapM (workerType sig env) inits
  let iter k its =
        let env' = foldr (uncurry Map.insert) (Map.delete ln env) (zip ps its)
            sig' f = if f == ln then Just (its, WBot) else sig f
            sites = [ ts | (f, ts) <- callSiteTypes sig' (Set.singleton ln) env' lb, f == ln, length ts == length ps ]
        in case foldM (zipWithM joinWT) its sites of
             Nothing -> Nothing
             Just its'
               | its' == its || k > (10 :: Int) -> Just its'
               | otherwise -> iter (k + 1) its'
  iter 0 its0

-- | What a pattern binds, matched against a value of a record type in a
-- worker: Nothing when it cannot be compiled there, Just Nothing when it
-- never matches (a tag the type has not got, a field its variant lacks).
patTypes :: WT -> Pat -> Maybe (Maybe [(Text, WT)])
patTypes t pat = case pat of
  PWild -> Just (Just [])
  PVar v -> Just (Just [(v, t)])
  PLit (IntLit _) | t == WInt -> Just (Just [])
  PRec tag fps | WRec vs <- t -> case lookup tag vs of
    Nothing -> Just Nothing
    Just fs -> do
      subs <- mapM (\(f, p) -> case patField fs f of
                      Nothing -> Just Nothing
                      Just (_, ft) -> patTypes ft p) fps
      pure (concat <$> sequence subs)
  _ -> Nothing

-- | A pattern's field of a variant: by name, or _0, _1, ... by position
patField :: [(Text, WT)] -> Text -> Maybe (Int, WT)
patField fs f = case T.stripPrefix "_" f >>= (readMaybe . T.unpack) of
  Just i | i >= 0, i < length fs, isNothing (lookup f fs) -> Just (i, snd (fs !! i))
  _ -> lookup f (zip (map fst fs) (zip [0 ..] (map snd fs)))

inInt64 :: Integer -> Bool
inInt64 n = n >= toInteger (minBound :: Int64) && n <= toInteger (maxBound :: Int64)

-- | The type of a builtin operator's result (Nothing: not in a worker)
binopType :: Text -> WT -> WT -> Maybe WT
binopType op lt rt
  | op `elem` ["<", ">", "<=", ">=", "==", "/="] = Just WInt
  | op `elem` ["+", "-", "*", "/"] = Just (arith lt rt)
  | op == "%" = if lt == WFloat || rt == WFloat then Nothing else Just WInt
  | otherwise = Nothing
  where arith WFloat _ = WFloat
        arith _ WFloat = WFloat
        arith WBot t = t
        arith t _ = t

appSpine :: Expr -> (Expr, [Expr])
appSpine = go []
  where go args (App f x) = go (x : args) f
        go args f = (f, args)

-- | An expression's type as far as it can be told (lenient: what is not
-- known is WBot, so that a record built with a field computed some other
-- way still says what its other fields are, and x / 2.0 is a float
-- whatever x is)
guessType :: (Text -> Maybe WSig) -> Map.Map Text WT -> Expr -> WT
guessType sig env e = case workerType sig env e of
  Just t -> t
  Nothing -> case e of
    BinOp op l r | let lt = guessType sig env l, let rt = guessType sig env r, wScalar lt, wScalar rt ->
      fromMaybe WBot (binopType op lt rt)
    -- (an argument that is not worker code, as  float i * 0.003 - 2.0  is
    -- not, for its float: a float on either side of arithmetic makes it
    -- one; a wrong guess only sends calls to the boxed code)
    BinOp op l r | op `elem` ["+", "-", "*", "/"]
                 , guessType sig env l == WFloat || guessType sig env r == WFloat -> WFloat
    -- (the prelude's float, under its module's prefix: _S<n>_float)
    App (Name f) _ | f == "float" || "_float" `T.isSuffixOf` f -> WFloat
    App (Builtin "float") _ -> WFloat
    Record tag bs
      | let fs = filter (not . skipBinding) bs
      , all (\b -> bindDomain b == Value && null (bindParams b)) fs ->
          fromMaybe WBot (wLimit (WRec [(tag, [ (bindName b, guessType sig env (bindBody b)) | b <- fs ])]))
    _ | (Name f, args@(_ : _)) <- appSpineW e, not (Map.member f env), Just (pts, rt) <- sig f
      , length args == length pts -> rt
    _ -> WBot

-- | The argument types at the calls of the candidates in an expression
-- (WBot: not known), with the types of the names in scope
callSiteTypes :: (Text -> Maybe WSig) -> Set.Set Text -> Map.Map Text WT -> Expr -> [(Text, [WT])]
callSiteTypes sig cands env0 = go env0
  where
    ty = guessType sig
    -- (following the names bound on the way: a call's arguments are often
    -- computed from them)
    go env e = case appSpine e of
      (Name f, args@(_ : _)) | Set.member f cands, not (Map.member f env) ->
        (f, map (ty env) args) : concatMap (go env) args
      _ | Just lp@(ln, ps, inits, lb) <- matchNativeTailLoop e ->
          -- (a loop: its variables have the loop's types)
          let its = fromMaybe (map (ty env) inits) (loopVarTypes sig env lp)
          in concatMap (go env) inits ++ go (foldr (uncurry Map.insert) (Map.delete ln env) (zip ps its)) lb
      _ -> case e of
        With b bs ->
          let env' = foldl' (\en bd -> if bindDomain bd == Value && null (bindParams bd)
                                         then Map.insert (bindName bd) (ty en (bindBody bd)) en
                                         else Map.delete (bindName bd) en)
                            env (filter (not . skipBinding) bs)
          in go env' b ++ concatMap (go env' . bindBody) bs
        Case scrut alts ->
          let sty = ty env scrut
          in go env scrut ++ concat
               [ maybe [] (go env') (altGuard a) ++ go env' (altBody a)
               | a <- alts
               , let env' = case patTypes sty (altPat a) of
                       Just (Just binds) -> foldr (uncurry Map.insert) env binds
                       _ -> foldr Map.delete env (patNames (altPat a)) ]
        Lam p b -> go (Map.delete (lamParamName p) env) b
        _ -> concatMap (go env) (exprChildren e)
    patNames p = case p of
      PVar v -> [v]
      PRec _ fps -> concatMap (patNames . snd) fps
      PList ps r -> concatMap patNames ps ++ maybe [] pure r
      _ -> []

-- | Which of a group of functions get workers, and their signatures. outer:
-- workers already planned that these may call. code: where to look for
-- calls of the candidates (to guess their parameter types).
planWorkers :: NCGState -> Map.Map Text (String, WSig) -> [(Text, [Text], Expr)] -> Map.Map Text WT -> [Expr]
            -> IO (Map.Map Text (String, WSig))
planWorkers st outer cands0 codeEnv code = do
  let cands1 = [c | c@(_, ps, _) <- cands0, not (null ps)]
      outerSig f = case Map.lookup f outer of
        Just (_, sg) -> Just sg
        Nothing -> builtinKey st f >>= builtinWSig
      -- one round: parameter types from the call sites, result types from
      -- the bodies; candidates that cannot be workers are dropped
      step (cands, sigs) =
        let names = Set.fromList [n | (n, _, _) <- cands]
            -- (a candidate not typed yet: nothing known about it)
            provisional = Map.fromList [(n, (map (const WBot) ps, WBot)) | (n, ps, _) <- cands]
            lookupSig f = case Map.lookup f sigs of
              Just s -> Just s
              Nothing -> case Map.lookup f provisional of
                Just s -> Just s
                Nothing -> outerSig f
            envOf n = case (Map.lookup n sigs, [ps | (m, ps, _) <- cands, m == n]) of
              (Just (pts, _), ps : _) -> Map.fromList (zip ps pts)
              _ -> Map.empty
            sites = concatMap (callSiteTypes lookupSig names codeEnv) code
                    ++ concat [callSiteTypes lookupSig names (envOf n) body | (n, _, body) <- cands]
            paramTypes n k = mapM (\i -> foldM joinWT WBot [ts !! i | (m, ts) <- sites, m == n, length ts == k])
                                  [0 .. k - 1]
            next = [ (c, (pts, rt))
                   | c@(n, ps, body) <- cands
                   , Just pts <- [paramTypes n (length ps)]
                   , let sigs' = Map.insert n (pts, maybe WBot snd (Map.lookup n sigs)) sigs
                         look f = case Map.lookup f sigs' of { Just s -> Just s; Nothing -> lookupSig f }
                   , Just rt <- [workerType look (Map.fromList (zip ps pts)) body] ]
        in ([c | (c, _) <- next], Map.fromList [(n, s) | ((n, _, _), s) <- next])
      infer k cs sigs =
        let (cs', sigs') = step (cs, sigs)
        in if k > (30 :: Int) || (map fst3 cs' == map fst3 cs && sigs' == sigs) then (cs', sigs')
           else infer (k + 1) cs' sigs'
      fst3 (a, _, _) = a
      (cands2, sigs2) = infer 0 cands1 Map.empty
      -- parameters nothing says anything about are taken to be integers;
      -- then the signatures must check with concrete types everywhere
      concrete = Map.map (\(pts, rt) -> (map wDefault pts, rt)) sigs2
      -- result types again with the concrete parameters, until they settle;
      -- a function whose result is still unknown (it never returns a value
      -- of its own) has no worker
      verify k cs sigs =
        let look f = case Map.lookup f sigs of { Just s -> Just s; Nothing -> outerSig f }
            retype (n, ps, body) = case Map.lookup n sigs of
              Just (pts, _) -> case workerType look (Map.fromList (zip ps pts)) body of
                Just rt -> Just (n, (pts, rt))
                Nothing -> Nothing
              Nothing -> Nothing
            typed = [(c, r) | c <- cs, Just r <- [retype c]]
            sigs' = Map.fromList (map snd typed)
            cs' = map fst typed
        in if (length cs' == length cs && sigs' == sigs) || k > (30 :: Int)
             then (cs', Map.filter (\(pts, rt) -> wKnown rt && all wKnown pts) sigs')
             else verify (k + 1) cs' sigs'
      -- (dropping one whose result stayed unknown leaves its callers to
      -- check again)
      settle cs sigs =
        let (cs', sigs') = verify 0 cs sigs
            kept = [c | c@(n, _, _) <- cs', Map.member n sigs']
        in if length kept == length cs then sigs' else settle kept sigs'
      finalSigs = settle cands2 concrete
  named <- mapM (\(n, sg@(pts, rt)) -> do
    wid <- freshId st
    let wname = "_w_" ++ sanitizeName n ++ "_" ++ show wid
    defs <- concat <$> mapM (wStructDefs st) (rt : pts)
    addTopDef st $ defs ++ "static " ++ wCType rt ++ " " ++ wname ++ "(" ++
      intercalate ", " (map wCType pts) ++ ");\n"
    pure (n, (wname, sg))) (Map.toList finalSigs)
  pure (Map.fromList named)

-- | A loop in boxed code (a function's tail recursion, see Optimize) whose
-- body a worker could run: made a function of the names it uses and its
-- variables, which gets the worker (the loop its fallback), and called.
-- The names' types are guessed from their values in the blocks around;
-- one whose is not known leaves the loop where it is.
liftLoop :: NCGState -> (Text, [Text], [Expr], Expr) -> IO (Maybe String)
liftLoop st (ln, ps, inits, lb) = do
  let isEffectiveGlobal fv = Set.member fv (ncgGlobals st) && Map.lookup fv (ncgScope st) == Just (cVarName fv)
      fvs = [ fv | fv <- Set.toList (exprFreeVars (foldr Lam lb ps))
                 , fv /= ln, Map.member fv (ncgScope st), not (isEffectiveGlobal fv) ]
      outerWorkers = Map.filterWithKey (\n _ -> isEffectiveGlobal n) (ncgWorkers st)
      outerSig f = case Map.lookup f outerWorkers of
        Just (_, sg) -> Just sg
        Nothing -> builtinKey st f >>= builtinWSig
      initFvs = [ fv | fv <- Set.toList (Set.unions (map exprFreeVars inits)), Map.member fv (ncgScope st) ]
      env = guessNames st outerSig (nub (fvs ++ initFvs))
      known v = Map.findWithDefault WBot v env /= WBot
      envK = Map.filter (/= WBot) env
  if not (all known fvs) || length ps + length fvs > 16 then pure Nothing else do
    cid <- freshId st
    let fname = T.pack ("_lift" ++ show cid)
        body' = substExpr ln (Name fname) (addCapArgs ln (length ps) fvs lb)
        call = foldl App (Name fname) (map Name fvs ++ inits)
    mine <- planWorkers st outerWorkers [(fname, fvs ++ ps, opOrToBinOp body')] envK [call]
    case Map.lookup fname mine of
      Nothing -> pure Nothing
      Just w -> do
        let st' = st { ncgWorkers = Map.insert fname w (ncgWorkers st) }
        _ <- emitFlatFn st' True fname (fvs ++ ps) body'
        registered <- readIORef (ncgFlatFns st)
        case Map.lookup fname registered of
          Nothing -> pure Nothing
          Just v -> Just <$> nExprToC st { ncgFlatLocal = Map.insert fname v (ncgFlatLocal st) } call

-- | Calls of f with its n arguments given the captured names first too
addCapArgs :: Text -> Int -> [Text] -> Expr -> Expr
addCapArgs _ _ [] e = e
addCapArgs f n caps e = go e
  where
    go x = case appSpine x of
      (Name g, args) | g == f, length args == n -> foldl App (Name f) (map Name caps ++ map go args)
      _ -> case x of
        Lam p b | lamParamName p == f -> x
        _ -> mapChildren go x

-- | Names a lambda in an expression binds (a block's code with one of
-- them named as a local function is not where that function is called)
shadowsIn :: Expr -> Set.Set Text
shadowsIn x = case x of
  Lam p b -> Set.insert (lamParamName p) (shadowsIn b)
  _ -> Set.empty

-- | The types of names a worker is given from the code around it (a local
-- function's captures, a lifted loop's names): from their values in the
-- blocks around, what these use in turn guessed likewise a few levels
-- deep, and the types the code generator knows. WBot: not known (no
-- worker, rather than one guessing it is an integer).
guessNames :: NCGState -> (Text -> Maybe WSig) -> [Text] -> Map.Map Text WT
guessNames st sig names = Map.fromList [ (c, guess (3 :: Int) c) | c <- names ]
  where
    defs = ncgLocalDefs st
    -- (builtins whose results are numbers, though not computed in a worker)
    sig' f = case sig f of
      Just s -> Just s
      Nothing -> case builtinKey st f of
        Just "len" -> Just ([WBot], WInt)
        _ -> Nothing
    guess k c = case (if k > 0 then Map.lookup c defs else Nothing) of
      Just e ->
        let fvs = Set.toList (exprFreeVars e)
            env = Map.fromList [ (v, t) | v <- fvs, let t = guess (k - 1) v, t /= WBot ]
        in case guessType sig' env e of
             WBot -> known c
             t -> t
      Nothing -> known c
    known c = case inferType st (Name c) of
      NInt -> WInt
      NFloat -> WFloat
      _ -> WBot

-- | Emit the worker of a flat function; returns the code its boxed
-- function starts with, to call it.
emitWorker :: NCGState -> String -> Text -> [Text] -> [String] -> Map.Map Text (String, WSig) -> Expr -> IO String
emitWorker st wname self params paramCVars workers body = do
  usedTypes <- newIORef []
  let (pts, rty) = snd (workers Map.! self)
      offVar = wname ++ "_off"
      wparams = ["_w" ++ show i | i <- [0 .. length params - 1]]
      locals0 = Map.fromList (zip params (zip wparams pts))
      failC = "goto _w_fail"
      sigOf f = case Map.lookup f workers of
        Just (_, sg) -> Just sg
        Nothing -> builtinKey st f >>= builtinWSig
      tyEnv ls = Map.map snd ls
      callW f args = fst (workers Map.! f) ++ "(" ++ intercalate ", " args ++ ")"
      dbl (c, WFloat) = c
      dbl (c, _) = "((double)(" ++ c ++ "))"
      noteType t = case t of
        WRec _ -> modifyIORef usedTypes (t :)
        _ -> pure ()
      -- a value of type `from` as one of type `to` (a record as a union
      -- with more variants, its fields likewise); when it cannot be, the
      -- worker gives up there (the boxed code runs the call)
      coerce (c, from) to
        | from == to || to == WBot = pure c
        | WRec vs <- from, WRec ws <- to = do
            noteType from
            noteType to
            cid <- freshId st
            let sv = "_cs" ++ show cid
                tv = "_ct" ++ show cid
                fromTagged = length vs > 1
                toTagged = length ws > 1
            arms <- mapM (\(i, (tag, fs)) -> case lookup tag (zip (map fst ws) (zip [0 :: Int ..] (map snd ws))) of
                      Just (j, gs) | map fst fs == map fst gs -> do
                        sets <- mapM (\((f, ft), (_, gt)) -> do
                                  fc <- coerce (sv ++ "." ++ wFieldC i f, ft) gt
                                  pure (tv ++ "." ++ wFieldC j f ++ " = " ++ fc ++ "; ")) (zip fs gs)
                        pure ((if fromTagged then "if (" ++ sv ++ ".tag == " ++ show i ++ ") " else "") ++
                              "{ " ++ (if toTagged then tv ++ ".tag = " ++ show j ++ "; " else "") ++ concat sets ++ "} ")
                      _ -> pure ((if fromTagged then "if (" ++ sv ++ ".tag == " ++ show i ++ ") " else "") ++
                                 "{ " ++ failC ++ "; } ")) (zip [0 :: Int ..] vs)
            pure ("({ " ++ wCType from ++ " " ++ sv ++ " = " ++ c ++ "; " ++ wCType to ++ " " ++ tv ++
                  " = " ++ wZero to ++ "; " ++ concat (if fromTagged then arms else take 1 arms) ++ tv ++ "; })")
        | from == WBot = pure c
        | otherwise = pure ("({ " ++ failC ++ "; " ++ wZero to ++ "; })")
      -- an expression and its type
      ex _ (IntLit n) = pure (cIntLit n, WInt)
      ex _ (FloatLit d) = pure ("((double)" ++ cDoubleLit d ++ ")", WFloat)
      ex ls (Name n) = pure (Map.findWithDefault (error "worker: unbound name") n ls)
      ex ls (BinOp op l r) = do
        lv@(lc, lt) <- ex ls l
        rv@(rc, rt) <- ex ls r
        let bothInt = lt /= WFloat && rt /= WFloat
        if op `elem` ["==", "/="]
          then pure (if bothInt
                       then ("(int64_t)(" ++ lc ++ " " ++ intCOp op ++ " " ++ rc ++ ")", WInt)
                       -- (mixed numbers compare by value)
                       else ("(int64_t)(" ++ dbl lv ++ " " ++ intCOp op ++ " " ++ dbl rv ++ ")", WInt))
          else if op `elem` ["<", ">", "<=", ">="]
          then pure (if bothInt then ("(int64_t)(" ++ lc ++ " " ++ intCOp op ++ " " ++ rc ++ ")", WInt)
                     else ("(int64_t)(" ++ dbl lv ++ " " ++ intCOp op ++ " " ++ dbl rv ++ ")", WInt))
          else if not bothInt
          then pure ("(" ++ dbl lv ++ " " ++ intCOp op ++ " " ++ dbl rv ++ ")", WFloat)
          else case lookup op [("+","add"),("-","sub"),("*","mul")] of
            Just bop -> pure ("({ int64_t _r; if (__builtin_" ++ bop ++ "_overflow(" ++ lc ++ ", " ++ rc ++
                              ", &_r)) " ++ failC ++ "; _r; })", WInt)
            Nothing -> do
              cid <- freshId st
              let dv = "_dv" ++ show cid
              pure ("({ int64_t " ++ dv ++ " = " ++ rc ++ "; if (" ++ dv ++ " == 0 || " ++ dv ++
                    " == -1) " ++ failC ++ "; (" ++ lc ++ ") " ++ intCOp op ++ " " ++ dv ++ "; })", WInt)
      ex ls e@(Case scrut alts)
        | Just (c, t, f) <- matchTruthiness scrut alts = do
            let ty = resultType ls e
            (cc, _) <- ex ls c
            tc <- ex ls t >>= \v -> coerce v ty
            fc <- ex ls f >>= \v -> coerce v ty
            pure ("(" ++ cc ++ " ? " ++ tc ++ " : " ++ fc ++ ")", ty)
        | otherwise = do
            -- (as statements, each alternative that matches setting the
            -- result and leaving)
            cid <- freshId st
            let ty = resultType ls e
                res = "_wcr" ++ show cid
                done = "_wcd" ++ show cid
            noteType ty
            stmts <- caseStmts ls scrut alts (\ls' b -> do
                       v <- ex ls' b
                       c <- coerce v ty
                       pure ("{ " ++ res ++ " = " ++ c ++ "; goto " ++ done ++ "; }"))
            pure ("({ " ++ wCType ty ++ " " ++ res ++ "; " ++ stmts ++ " " ++ done ++ ": ; " ++ res ++ "; })", ty)
      ex ls e
        | Just (ln, ps, inits, lb) <- matchNativeTailLoop e = do
            cid <- freshId st
            let vars = ["_wv" ++ show cid ++ "_" ++ show i | i <- [0 .. length ps - 1]]
                top = "_wloop" ++ show cid
                done = "_wdone" ++ show cid
                res = "_wres" ++ show cid
                ty = resultType ls e
            noteType ty
            let vtys = maybe (error "worker: untyped loop") (map wDefault)
                         (loopVarTypes sigOf (tyEnv ls) (ln, ps, inits, lb))
            mapM_ noteType vtys
            ivs <- mapM (\(a, vt) -> ex ls a >>= \v -> (\c -> (c, vt)) <$> coerce v vt) (zip inits vtys)
            let ls' = foldr (uncurry Map.insert) (Map.delete ln ls) (zip ps (zip vars vtys))
            bodyS <- tl (ln, vars, vtys, top, ty, \c -> "{ " ++ res ++ " = " ++ c ++ "; goto " ++ done ++ "; }") ls' lb
            pure ("({ " ++ concat [wCType t ++ " " ++ v ++ " = " ++ c ++ "; " | (v, (c, t)) <- zip vars ivs] ++
                  wCType ty ++ " " ++ res ++ "; " ++ top ++ ": " ++ cancelCheck ++ bodyS ++ " " ++ done ++ ": ; " ++ res ++ "; })", ty)
      ex ls (With b bs) = do
        (decls, ls') <- bindings ls (filter (not . skipBinding) bs)
        (bc, bt) <- ex ls' b
        pure ("({ " ++ decls ++ bc ++ "; })", bt)
      ex ls (Record tag bs) = do
        fcs <- mapM (\b -> (,) (bindName b) <$> ex ls (bindBody b)) (filter (not . skipBinding) bs)
        let ty = WRec [(tag, [ (f, t) | (f, (_, t)) <- fcs ])]
        noteType ty
        pure (if null fcs then "(" ++ wZero ty ++ ")"
              else "((" ++ wCType ty ++ "){ " ++ intercalate ", " [ "." ++ wFieldC 0 f ++ " = " ++ c | (f, (c, _)) <- fcs ] ++ " })", ty)
      ex ls (FieldAccess e f) = do
        (c, t) <- ex ls e
        case t of
          WRec [(_, fs)] | Just ft <- lookup f fs -> pure ("(" ++ c ++ ")." ++ wFieldC 0 f, ft)
          _ -> error "worker: field of a non-record"
      ex ls e
        | (Name f, args@(_ : _)) <- appSpineW e, not (Map.member f ls), not (Map.member f workers)
        , Just b <- builtinKey st f, Just (_, rt) <- builtinWSig b = do
            avs <- mapM (ex ls) args
            cid <- freshId st
            let r = "_wb" ++ show cid
                toInt conv = case avs of
                  [(c, WFloat)] -> "({ double " ++ r ++ " = " ++ conv ++ "(" ++ c ++ "); if (!(" ++ r ++
                                   " >= -9223372036854775808.0 && " ++ r ++ " < 9223372036854775808.0)) " ++
                                   failC ++ "; (int64_t)" ++ r ++ "; })"
                  [(c, _)] -> c
                  _ -> error "worker: builtin arity"
                cs = map fst avs
            pure (case (b, cs) of
              ("float", _) -> (dbl (head avs), rt)
              ("floor", _) -> (toInt "floor", rt)
              ("ceil", _) -> (toInt "ceil", rt)
              ("round", _) -> (toInt "round", rt)
              ("bitAnd", [x, y]) -> ("((" ++ x ++ ") & (" ++ y ++ "))", rt)
              ("bitOr", [x, y]) -> ("((" ++ x ++ ") | (" ++ y ++ "))", rt)
              ("bitXor", [x, y]) -> ("((" ++ x ++ ") ^ (" ++ y ++ "))", rt)
              ("_fmath1", [k, _]) -> ("({ double " ++ r ++ "; if (milang_sys_fmath1((int)(" ++ k ++ "), " ++
                                      dbl (avs !! 1) ++ ", &" ++ r ++ ") != 0) " ++ failC ++ "; " ++ r ++ "; })", rt)
              ("_fmath2", [k, _, _]) -> ("({ double " ++ r ++ "; if (milang_sys_fmath2((int)(" ++ k ++ "), " ++
                                         dbl (avs !! 1) ++ ", " ++ dbl (avs !! 2) ++ ", &" ++ r ++ ") != 0) " ++
                                         failC ++ "; " ++ r ++ "; })", rt)
              _ -> error "worker: unsupported builtin")
      ex ls e
        | (Name f, args@(_ : _)) <- appSpine e, not (Map.member f ls), Just (fpts, rt) <- sigOf f = do
            acs <- mapM (\(a, p) -> ex ls a >>= \v -> coerce v p) (zip args fpts)
            pure ("({ " ++ wCType rt ++ " _c = " ++ callW f acs ++ "; if (__builtin_expect(mi_int_fail, 0)) " ++
                  failC ++ "; _c; })", rt)
      ex _ _ = error "worker: unsupported expression"
      resultType ls e = case workerType sigOf (tyEnv ls) e of
        Just t -> wDefault t
        Nothing -> error "worker: untyped expression"
      bindings ls [] = pure ("", ls)
      bindings ls (b:rest) = do
        cid <- freshId st
        let v = "_wl" ++ show cid
        (c, t) <- ex ls (bindBody b)
        noteType t
        (more, ls') <- bindings (Map.insert (bindName b) (v, t) ls) rest
        pure (wCType t ++ " " ++ v ++ " = " ++ c ++ "; " ++ more, ls')
      -- a case as statements: for each alternative, its test, then the
      -- names it binds and `arm` of its body (which leaves: returns, jumps
      -- to a loop or past the case); when none matches, the worker gives up
      caseStmts ls scrut alts arm = do
        cid <- freshId st
        let sv = "_ws" ++ show cid
        (sc, stTy) <- ex ls scrut
        noteType stTy
        alts' <- mapM (\(Alt pat g b) -> do
                   m <- patC sv stTy pat
                   case m of
                     Nothing -> pure ""
                     Just (conds, binds) -> do
                       decls <- mapM (\(n, (c, t)) -> do
                                  vid <- freshId st
                                  let v = "_wp" ++ show vid
                                  pure ((n, (v, t)), wCType t ++ " " ++ v ++ " = " ++ c ++ "; ")) binds
                       let ls' = foldr (uncurry Map.insert) ls (map fst decls)
                       bodyS <- arm ls' b
                       guardS <- case g of
                         Nothing -> pure bodyS
                         Just ge -> do
                           (gc, _) <- ex ls' ge
                           pure ("if (" ++ gc ++ ") " ++ bodyS)
                       pure ("if (" ++ (if null conds then "1" else intercalate " && " conds) ++ ") { " ++
                             concatMap snd decls ++ guardS ++ " } ")) alts
        pure ("{ " ++ wCType stTy ++ " " ++ sv ++ " = " ++ sc ++ "; " ++ concat alts' ++ failC ++ "; }")
      -- a pattern's tests and bindings against C value v of type t
      -- (Nothing: it never matches)
      patC v t pat = case pat of
        PWild -> pure (Just ([], []))
        PVar n -> pure (Just ([], [(n, (v, t))]))
        PLit (IntLit n) -> pure (Just (["(" ++ v ++ ") == " ++ cIntLit n], []))
        PRec tag fps | WRec vs <- t, Just i <- lookup tag (zip (map fst vs) [0 :: Int ..]) -> do
          let fs = snd (vs !! i)
              tagC = [ "(" ++ v ++ ").tag == " ++ show i | length vs > 1 ]
          subs <- mapM (\(f, p) -> case patField fs f of
                          Nothing -> pure Nothing
                          Just (k, ft) -> patC ("(" ++ v ++ ")." ++ wFieldC i (fst (fs !! k))) ft p) fps
          pure (fmap (\rs -> (tagC ++ concatMap fst rs, concatMap snd rs)) (sequence subs))
        _ -> pure Nothing
      -- statements for an expression in tail position: in the loop (name,
      -- variables and their types, label) whose own calls jump back to the
      -- label, ending with `finish` of the result (of type resTy)
      tl (ln, vars, vtys, top, _, _) ls e
        | Just args <- matchCallChain ln e, length args == length vars, not (Map.member ln ls) = do
            avs <- mapM (\(a, vt) -> ex ls a >>= \v -> (\c -> (c, vt)) <$> coerce v vt) (zip args vtys)
            cid <- freshId st
            let tmps = ["_wt" ++ show cid ++ "_" ++ show i | i <- [0 .. length vars - 1]]
            pure ("{ " ++ concat [wCType t ++ " " ++ tv ++ " = " ++ a ++ "; " | (tv, (a, t)) <- zip tmps avs] ++
                  concat [w ++ " = " ++ tv ++ "; " | (w, tv) <- zip vars tmps] ++ "goto " ++ top ++ "; }")
      tl ctx ls (Case scrut alts)
        | Just (c, t, e) <- matchTruthiness scrut alts = do
            (cc, _) <- ex ls c
            ts <- tl ctx ls t
            es <- tl ctx ls e
            pure ("if (" ++ cc ++ ") " ++ ts ++ " else " ++ es)
        | Just (_, stTy) <- scrutTy ls scrut, WRec _ <- stTy =
            caseStmts ls scrut alts (\ls' b -> tl ctx ls' b)
        | otherwise = do
            cid <- freshId st
            let sv = "_ws" ++ show cid
            (sc, _) <- ex ls scrut
            -- (alternatives after a wildcard are never reached)
            let (lits, rest) = break (\(Alt pat _ _) -> pat == PWild) alts
            arms <- mapM (\(Alt pat _ b) -> do
                      bs <- tl ctx ls b
                      pure (case pat of
                              PLit (IntLit n) -> "if (" ++ sv ++ " == " ++ cIntLit n ++ ") " ++ bs ++ " else "
                              _ -> "")) lits
            final <- case rest of
              (Alt _ _ wb : _) -> tl ctx ls wb
              [] -> pure (failC ++ ";")
            pure ("{ int64_t " ++ sv ++ " = " ++ sc ++ "; " ++ concat arms ++ final ++ " }")
      tl ctx ls e@(With b bs)
        | Nothing <- matchNativeTailLoop e = do
            (decls, ls') <- bindings ls (filter (not . skipBinding) bs)
            bs' <- tl ctx ls' b
            pure ("{ " ++ decls ++ bs' ++ " }")
      tl (_, _, _, _, resTy, finish) ls e = do
        v <- ex ls e
        finish <$> coerce v resTy
      scrutTy ls scrut = (,) () . wDefault <$> workerType sigOf (tyEnv ls) scrut
  bodyS <- tl (self, wparams, pts, "_w_top", rty, \c -> "return " ++ c ++ ";") locals0 body
  used <- readIORef usedTypes
  defs <- concat <$> mapM (wStructDefs st) (nub (rty : pts ++ used))
  addTopDef st $ defs ++ unlines
    [ "static int " ++ offVar ++ " = 0;"
    , "static " ++ wCType rty ++ " " ++ wname ++ "(" ++
      intercalate ", " [wCType t ++ " " ++ w | (w, t) <- zip wparams pts] ++ ") {"
    , "  _w_top: __attribute__((unused)); " ++ cancelCheck
    , "  " ++ bodyS
    , "  _w_fail: __attribute__((unused));"
    , "  mi_int_fail = 1; return " ++ wZero rty ++ ";"
    , "}"
    , ""
    ]
  -- (a record argument is converted when it is one of the struct's shapes,
  -- with its fields computed: the struct's _from)
  let recArgs = [ (i, cv, t) | (i, cv, t@(WRec _)) <- zip3 [0 :: Int ..] paramCVars pts ]
      recVar i = "_wa" ++ show i
      guardC = intercalate " && " $
        [ cv ++ ".type == " ++ (if t == WFloat then "MI_FLOAT" else "MI_INT")
        | (cv, t) <- zip paramCVars pts, wScalar t ] ++
        [ wStructName t ++ "_from(" ++ cv ++ ", &" ++ recVar i ++ ")" | (i, cv, t) <- recArgs ]
      argC = [ case t of
                 WFloat -> cv ++ ".as.f"
                 WRec _ -> recVar i
                 _ -> cv ++ ".as.i"
             | (i, cv, t) <- zip3 [0 :: Int ..] paramCVars pts ]
      boxC = case rty of
        WFloat -> "mi_float"
        WRec _ -> wStructName rty ++ "_box"
        _ -> "mi_int"
  pure $ "  if (!__atomic_load_n(&" ++ offVar ++ ", __ATOMIC_RELAXED)) {\n" ++
         concat [ "    " ++ wStructName t ++ " " ++ recVar i ++ ";\n" | (i, _, t) <- recArgs ] ++
         "    if (" ++ (if null guardC then "1" else guardC) ++ ") {\n" ++
         "      " ++ wCType rty ++ " _wr = " ++ wname ++ "(" ++ intercalate ", " argC ++ ");\n" ++
         "      if (!mi_int_fail) return " ++ boxC ++ "(_wr);\n" ++
         "      mi_int_fail = 0; __atomic_store_n(&" ++ offVar ++ ", 1, __ATOMIC_RELAXED);\n" ++
         "    }\n  }\n"

-- | The closure value of a binding that has a flat function: curried
-- lambdas whose innermost body is the saturated call, which compiles to a
-- call of the flat function, instead of a second copy of the body. Its
-- outermost closure must carry the flat function's env (ncgForceCaptures),
-- since that call passes the closure's env along.
flatWrapper :: Text -> Expr -> Expr
flatWrapper name e = go e []
  where
    go (Lam p b) ps = Lam p (go b (lamParamName p : ps))
    go _ ps = foldl App (Name name) (map Name (reverse ps))

-- | The state and expression to compile a binding's value with: the flat
-- wrapper when the binding has a flat function in this group.
flatBinding :: NCGState -> Binding -> Expr -> (NCGState, Expr)
flatBinding st b bodyExpr = case Map.lookup (bindName b) (ncgFlatGroup st) of
  Just caps | bindDomain b /= Lazy ->
    ( st { ncgForceCaptures = Just caps
         , ncgSelfNames = Set.insert (bindName b) (ncgSelfNames st)
         , ncgFlatGroup = Map.empty }
    , flatWrapper (bindName b) bodyExpr )
  _ -> (st { ncgFlatGroup = Map.empty }, bodyExpr)

-- ── Unboxed Integer Loop Optimization ──────────────────────────────

-- | Check if an expression is guaranteed to produce an int value,
-- given a set of variable names known to be int-typed.
isKnownInt :: Set.Set Text -> Expr -> Bool
isKnownInt _    (IntLit n) = n >= toInteger (minBound :: Int64) && n <= toInteger (maxBound :: Int64)
isKnownInt ints (Name n)   = Set.member n ints
isKnownInt ints (BinOp op l r)
  | op `elem` ["+","-","*","/","%","==","/=","<",">","<=",">="]
  = isKnownInt ints l && isKnownInt ints r
isKnownInt _ _ = False

-- | Literals, names and builtin operators over them: no calls, so evaluating
-- it twice has no observable effect.
isSimpleOperand :: Expr -> Bool
isSimpleOperand (IntLit _) = True
isSimpleOperand (Name _) = True
isSimpleOperand (BinOp op l r) = isBuiltinOp op && op /= ":" && isSimpleOperand l && isSimpleOperand r
isSimpleOperand _ = False

-- | Check that an expression contains no float literals.
-- Used to reject int-typed TCO loops when conditions compare against floats.
noFloatLits :: Expr -> Bool
noFloatLits (FloatLit _) = False
noFloatLits (SizedFloat {}) = False
noFloatLits (BinOp _ l r) = noFloatLits l && noFloatLits r
noFloatLits (App f x) = noFloatLits f && noFloatLits x
noFloatLits _ = True

-- | Check if a TCO loop body only uses int operations — all base-case
-- returns and tail-call arguments are int expressions on the given names.
isIntBody :: Set.Set Text -> Text -> Int -> Expr -> Bool
isIntBody ints funcName nparams = go
  where
    go (Case scrut alts)
      | Just (cond, thenBr, elseBr) <- matchTruthiness scrut alts
      -- The condition must be side-effect free: on overflow the unboxed loop
      -- re-runs the current iteration in the generic loop.
      = noFloatLits cond && isSimpleOperand cond && go thenBr && go elseBr
    go (Case scrut alts)
      -- Non-truthiness case: scrutinee must be int, patterns must be int-compatible
      | isKnownInt ints scrut
      , all isIntAlt alts = all (\(Alt _ _ b) -> go b) alts
      | otherwise = False
    go (With b bs)
      -- Only allow With if all bindings are int-valued (safe to emit in unboxed context)
      = all (\bi -> isKnownInt ints (bindBody bi)) bs && go b
    go e
      | Just args <- matchCallChain funcName e
      , length args == nparams = all (isKnownInt ints) args
    go e = isKnownInt ints e

    isIntAlt (Alt (PLit (IntLit _)) Nothing _) = True
    isIntAlt (Alt PWild Nothing _) = True
    isIntAlt _ = False

-- | Emit an expression as an int64_t value (no MiVal boxing).
-- Only used inside unboxed int loops (ncgDeopt is set): whenever the result
-- would not be a plain int64 -- arithmetic overflow (needs a bignum), a zero
-- or -1 divisor, or a non-MI_INT operand -- control jumps to the loop's
-- deopt label, which re-runs the iteration in the generic MiVal loop.
nExprToInt :: NCGState -> Expr -> IO String
nExprToInt _  (IntLit n)
  | n >= toInteger (minBound :: Int64) && n <= toInteger (maxBound :: Int64) = pure (cIntLit n)
nExprToInt st (Name n)
  | Set.member n (ncgUnboxed st), Just cname <- Map.lookup n (ncgScope st) = pure cname
nExprToInt st (BinOp op l r)
  | op `elem` ["==","/=","<",">","<=",">="] = do
    lc <- nExprToInt st l
    rc <- nExprToInt st r
    pure $ "(int64_t)(" ++ lc ++ " " ++ intCOp op ++ " " ++ rc ++ ")"
  | Just bop <- lookup op [("+","add"),("-","sub"),("*","mul")] = do
    lc <- nExprToInt st l
    rc <- nExprToInt st r
    pure $ "({ int64_t _r; if (__builtin_" ++ bop ++ "_overflow(" ++ lc ++ ", " ++ rc ++
           ", &_r)) goto " ++ deoptLabel st ++ "; _r; })"
  | op == "/" || op == "%" = do
    lc <- nExprToInt st l
    rc <- nExprToInt st r
    cid <- freshId st
    let dv = "_dv" ++ show cid
    pure $ "({ int64_t " ++ dv ++ " = " ++ rc ++ "; if (" ++ dv ++ " == 0 || " ++ dv ++
           " == -1) goto " ++ deoptLabel st ++ "; (" ++ lc ++ ") " ++ intCOp op ++ " " ++ dv ++ "; })"
nExprToInt st expr = do
  c <- nExprToC st expr
  cid <- freshId st
  let v = "_iv" ++ show cid
  pure $ "({ MiVal " ++ v ++ " = " ++ c ++ "; if (" ++ v ++ ".type != MI_INT) goto " ++
         deoptLabel st ++ "; " ++ v ++ ".as.i; })"

deoptLabel :: NCGState -> String
deoptLabel st = case ncgDeopt st of
  Just l  -> l
  Nothing -> error "nExprToInt used outside an unboxed int loop"

-- | An int64 C literal (INT64_MIN cannot be written directly as a literal).
cIntLit :: Integer -> String
cIntLit n
  | n == toInteger (minBound :: Int64) = "INT64_MIN"
  | otherwise = show n ++ "LL"

intCOp :: Text -> String
intCOp "==" = "=="; intCOp "/=" = "!="; intCOp "<" = "<"; intCOp ">" = ">"
intCOp "<=" = "<="; intCOp ">=" = ">="; intCOp "+" = "+"; intCOp "-" = "-"
intCOp "*" = "*"; intCOp "/" = "/"; intCOp "%" = "%"
intCOp op = error $ "intCOp: unsupported " ++ T.unpack op

-- ── Float Loop Optimization ───────────────────────────────────────

-- | Check if an expression is known to produce a float
isKnownFloat :: Set.Set Text -> Expr -> Bool
isKnownFloat _      (FloatLit _) = True
isKnownFloat _      (IntLit _)   = True  -- int promotes to float
isKnownFloat floats (Name n)     = Set.member n floats
isKnownFloat floats (BinOp op l r)
  | op `elem` ["+","-","*","/"]
  = isKnownFloat floats l && isKnownFloat floats r
isKnownFloat _ _ = False

-- | Check if a TCO loop body only uses float operations
isFloatBody :: Set.Set Text -> Text -> Int -> Expr -> Bool
isFloatBody floats funcName nparams = go
  where
    go (Case scrut alts)
      | Just (_, thenBr, elseBr) <- matchTruthiness scrut alts
      = go thenBr && go elseBr
    -- (Non-truthiness cases are not supported by nTailBodyToFloatC.)
    go (Case _ _) = False
    go (With b bs)
      = all (\bi -> isKnownFloat floats (bindBody bi) || isKnownInt Set.empty (bindBody bi)) bs && go b
    go e
      -- Every argument must be a float for certain (a bare int literal would
      -- make the parameter an int, with int semantics, in the generic loop).
      | Just args <- matchCallChain funcName e
      , length args == nparams = all (isFloatStrict floats) args
    go e = isKnownFloat floats e

-- | Emit an expression as a double value (no MiVal boxing)
nExprToFloat :: NCGState -> Expr -> IO String
nExprToFloat _ (FloatLit f) = pure (cDoubleLit f)
nExprToFloat _ (IntLit n)   = pure (show n ++ ".0")
nExprToFloat st (Name n)
  | Set.member n (ncgUnboxed st) =
    case Map.lookup n (ncgScope st) of
      Just cname -> pure cname  -- bare double variable
      Nothing    -> pure "0.0"
  | otherwise = do
    c <- nExprToC st (Name n)
    pure $ miAsFloat c
nExprToFloat st (BinOp op l r)
  -- Only genuinely float arithmetic may be done in double; an all-int
  -- subexpression (e.g. `n / 2` on an int) keeps int semantics via nExprToC.
  | isFloatStrict (knownFloatSet st) (BinOp op l r) = do
    lc <- nExprToFloat st l
    rc <- nExprToFloat st r
    pure $ floatArith op lc rc
nExprToFloat st expr = do
  c <- nExprToC st expr
  pure $ miAsFloat c

-- | Safe MiVal-to-double conversion: handles every numeric representation at
-- runtime and raises a type error otherwise (evaluates c exactly once).
miAsFloat :: String -> String
miAsFloat c = "mi_as_double(" ++ c ++ ")"

-- | Emit a double arithmetic or comparison (IEEE semantics: x / 0.0 is inf/nan).
floatArith :: Text -> String -> String -> String
floatArith op lc rc = "(" ++ lc ++ " " ++ floatCOp op ++ " " ++ rc ++ ")"

-- | Is this expression float-valued for certain, given the set of names
-- known to hold doubles?  Unlike isKnownFloat, int literals don't count
-- on their own: an arithmetic op is float only if some operand is float.
isFloatStrict :: Set.Set Text -> Expr -> Bool
isFloatStrict _      (FloatLit _) = True
isFloatStrict floats (Name n)     = Set.member n floats
isFloatStrict floats (BinOp op l r)
  | op `elem` ["+","-","*","/"]
  = isKnownFloat floats l && isKnownFloat floats r
    && (isFloatStrict floats l || isFloatStrict floats r)
isFloatStrict _ _ = False

floatCOp :: Text -> String
floatCOp "+" = "+"; floatCOp "-" = "-"; floatCOp "*" = "*"; floatCOp "/" = "/"
floatCOp "==" = "=="; floatCOp "/=" = "!="; floatCOp "<" = "<"; floatCOp ">" = ">"
floatCOp "<=" = "<="; floatCOp ">=" = ">="
floatCOp op = error $ "floatCOp: unsupported " ++ T.unpack op

-- | Emit expression as a bare double, handling both unboxed and MiVal variables correctly.
safeExprToFloat :: NCGState -> Expr -> NType -> IO String
safeExprToFloat _ (FloatLit f) _ = pure (cDoubleLit f)
safeExprToFloat _ (IntLit n)   _ = pure (show n ++ ".0")
safeExprToFloat st (Name n) NFloat
  | Set.member n (ncgUnboxed st) =
    case Map.lookup n (ncgScope st) of
      Just cname -> pure cname  -- bare double variable
      Nothing    -> pure "0.0"
  | otherwise = do c <- nExprToC st (Name n); pure $ "(" ++ c ++ ").as.f"
safeExprToFloat st expr NInt = do c <- nExprToC st expr; pure $ "(double)(" ++ c ++ ").as.i"
safeExprToFloat st (BinOp op l r) NFloat
  | op `elem` ["+","-","*","/"] = do
  let lt = inferType st l
      rt = inferType st r
  lc <- safeExprToFloat st l lt
  rc <- safeExprToFloat st r rt
  pure $ floatArith op lc rc
safeExprToFloat st expr NUnknown = do c <- nExprToC st expr; pure $ miAsFloat c
safeExprToFloat st expr _ = do c <- nExprToC st expr; pure $ "(" ++ c ++ ").as.f"

-- | Compile TCO loop body with int64_t variables (fully unboxed).
-- Tail calls update int64_t vars and goto; base cases re-box with mi_int().
nTailBodyToIntC :: NCGState -> Text -> Int -> [String] -> String -> Expr -> IO String
nTailBodyToIntC st funcName nparams paramVars label expr
  -- Tail call: compute new int values, reset arena, goto
  | Just args <- matchCallChain funcName expr
  , length args == nparams = do
    argCs <- mapM (nExprToInt st) args
    cid <- freshId st
    let tmpVars = ["_tc_" ++ show cid ++ "_" ++ show i | i <- [0::Int .. nparams - 1]]
        markVar = label ++ "_am"
        tmpDecls = concat ["int64_t " ++ tv ++ " = " ++ ac ++ "; " | (tv, ac) <- zip tmpVars argCs]
        assignments = concat [pv ++ " = " ++ tv ++ "; " | (pv, tv) <- zip paramVars tmpVars]
    pure $ "({ " ++ tmpDecls ++ "mi_arena_reset(" ++ markVar ++ "); " ++
           assignments ++ "goto " ++ label ++ "; mi_int(0); })"

nTailBodyToIntC st funcName nparams paramVars label (Case scrut alts) =
  case matchTruthiness scrut alts of
    Just (cond, thenBr, elseBr) -> do
      condC <- nExprToInt st cond
      thenC <- nTailBodyToIntC st funcName nparams paramVars label thenBr
      elseC <- nTailBodyToIntC st funcName nparams paramVars label elseBr
      pure $ "(" ++ condC ++ " ? " ++ thenC ++ " : " ++ elseC ++ ")"
    Nothing
      -- Int scrutinee with int-compatible patterns: direct int comparison
      | isKnownInt (knownIntSet st) scrut -> do
        sc <- nExprToInt st scrut
        altPairs <- mapM (intTailAlt st funcName nparams paramVars label sc) alts
        pure $ buildTernaryChain altPairs
      | otherwise ->
        -- Fallback to MiVal for non-int cases
        nTailBodyToC st funcName nparams paramVars label (Case scrut alts)
  where
    intTailAlt s fn np pv lbl scC (Alt (PLit (IntLit n)) Nothing body) = do
      bodyC <- nTailBodyToIntC s fn np pv lbl body
      pure ("(" ++ scC ++ " == " ++ show n ++ ")", bodyC)
    intTailAlt s fn np pv lbl _ (Alt PWild Nothing body) = do
      bodyC <- nTailBodyToIntC s fn np pv lbl body
      pure ("1", bodyC)
    intTailAlt s fn np pv lbl _ (Alt _ _ body) = do
      bodyC <- nTailBodyToIntC s fn np pv lbl body
      pure ("0 /* unsupported pattern */", bodyC)

nTailBodyToIntC st funcName nparams paramVars label (With body bindings) = do
  let runtimeBs = filter (not . skipBinding) bindings
  if null runtimeBs
    then nTailBodyToIntC st funcName nparams paramVars label body
    else do
      (bindDecls, newScope, typedSt) <- emitBindings (withLocal body runtimeBs st) runtimeBs
      let bodyScope = enterBindings typedSt newScope
      bodyC <- nTailBodyToIntC bodyScope funcName nparams paramVars label body
      pure $ "({ " ++ concat bindDecls ++ bodyC ++ "; })"

-- Base case: re-box int result as MiVal
nTailBodyToIntC st _ _ _ _ expr
  | isKnownInt (knownIntSet st) expr = do
    c <- nExprToInt st expr
    pure $ "mi_int(" ++ c ++ ")"
  | otherwise = nExprToC st expr

-- | Compile TCO loop body with double variables (fully unboxed float loop).
nTailBodyToFloatC :: NCGState -> Text -> Int -> [String] -> String -> Expr -> IO String
nTailBodyToFloatC st funcName nparams paramVars label expr
  | Just args <- matchCallChain funcName expr
  , length args == nparams = do
    argCs <- mapM (nExprToFloat st) args
    cid <- freshId st
    let tmpVars = ["_tc_" ++ show cid ++ "_" ++ show i | i <- [0::Int .. nparams - 1]]
        markVar = label ++ "_am"
        tmpDecls = concat ["double " ++ tv ++ " = " ++ ac ++ "; " | (tv, ac) <- zip tmpVars argCs]
        assignments = concat [pv ++ " = " ++ tv ++ "; " | (pv, tv) <- zip paramVars tmpVars]
    pure $ "({ " ++ tmpDecls ++ "mi_arena_reset(" ++ markVar ++ "); " ++
           assignments ++ "goto " ++ label ++ "; mi_float(0); })"

nTailBodyToFloatC st funcName nparams paramVars label (Case scrut alts) =
  case matchTruthiness scrut alts of
    Just (cond, thenBr, elseBr) -> do
      condC <- emitCondCheck st cond
      thenC <- nTailBodyToFloatC st funcName nparams paramVars label thenBr
      elseC <- nTailBodyToFloatC st funcName nparams paramVars label elseBr
      pure $ "(" ++ condC ++ " ? " ++ thenC ++ " : " ++ elseC ++ ")"
    Nothing -> nTailBodyToC st funcName nparams paramVars label (Case scrut alts)

nTailBodyToFloatC st funcName nparams paramVars label (With body bindings) = do
  let runtimeBs = filter (not . skipBinding) bindings
  if null runtimeBs
    then nTailBodyToFloatC st funcName nparams paramVars label body
    else do
      (bindDecls, newScope, typedSt) <- emitBindings (withLocal body runtimeBs st) runtimeBs
      let bodyScope = enterBindings typedSt newScope
      bodyC <- nTailBodyToFloatC bodyScope funcName nparams paramVars label body
      pure $ "({ " ++ concat bindDecls ++ bodyC ++ "; })"

nTailBodyToFloatC st _ _ _ _ expr
  | isFloatStrict (knownFloatSet st) expr = do
    c <- nExprToFloat st expr
    pure $ "mi_float(" ++ c ++ ")"
  | otherwise = nExprToC st expr

-- | Types of loop parameters that hold on every iteration: start from the
-- initial arguments' types and drop any that some recursive call's argument
-- doesn't preserve, until nothing changes.
stableParamTypes :: NCGState -> Text -> [Text] -> Expr -> [NType] -> [(Text, NType)]
stableParamTypes st funcName params body = go
  where
    calls = [args | args <- collectSelfCalls funcName body, length args == length params]
    go tys =
      let st' = withKnownTypes st [(p, t) | (p, t) <- zip params tys, t /= NUnknown]
          tys' = [ if t /= NUnknown && all (\args -> inferType st' (args !! i) == t) calls
                     then t else NUnknown
                 | (i, t) <- zip [0..] tys ]
      in if tys' == tys then zip params tys else go tys'

-- | All call chains to funcName anywhere in an expression (over-approximation
-- of the recursive calls; shadowing is ignored, which only makes it stricter).
collectSelfCalls :: Text -> Expr -> [[Expr]]
collectSelfCalls funcName = go
  where
    go e = here e ++ concatMap go (exprChildren e)
    here e = maybe [] pure (matchCallChain funcName e)

-- | Match a tail-recursive With pattern produced by wrapTailRecBindings.
-- Returns (loopName, paramNames, initArgExprs, loopBody)
matchNativeTailLoop :: Expr -> Maybe (Text, [Text], [Expr], Expr)
matchNativeTailLoop (With callExpr [b])
  | bindDomain b == Value
  , not (null params)
  , let funcName = bindName b
  , Just initArgs <- matchCallChain funcName callExpr
  , length initArgs == length params
    -- The loop doesn't bind funcName itself, so an initial argument that
    -- calls it (e.g. `(f a (f b c)) <- {f = ...}`) would be left dangling.
  , not (any (Set.member funcName . exprFreeVars) initArgs)
  , allTailCalls funcName (length params) lamBody
  = Just (funcName, params, initArgs, lamBody)
  where
    (params, lamBody) = unwrapLams' (bindBody b)
    unwrapLams' (Lam p body) = let (ps, b') = unwrapLams' body in (lamParamName p : ps, b')
    unwrapLams' body = ([], body)
matchNativeTailLoop _ = Nothing

-- | Match a chain of App calls: App(App(Name f, a1), a2) → Just [a1, a2]
matchCallChain :: Text -> Expr -> Maybe [Expr]
matchCallChain funcName expr = go expr []
  where
    go (App f x) args = go f (x : args)
    go (Name n) args | n == funcName = Just args
    go _ _ = Nothing

-- | Check if all occurrences of funcName are in tail position
allTailCalls :: Text -> Int -> Expr -> Bool
allTailCalls funcName nparams body = tailCheck body
  where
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

-- | Compile a loop body with tail calls as gotos.
-- In tail position, self-calls update loop vars and goto the label.
-- In non-tail position, falls through to normal nExprToC.
-- | Whether the body calls the function (saturated) in a tail position, as
-- nTailBodyToC turns into a loop.
hasSelfTailCall :: Text -> Int -> Expr -> Bool
hasSelfTailCall name nparams = go
  where
    go e | Just args <- matchCallChain name e, length args == nparams = True
    go (Case _ alts) = any (\(Alt _ _ b) -> go b) alts
    go (With b _) = go b
    go _ = False

nTailBodyToC :: NCGState -> Text -> Int -> [String] -> String -> Expr -> IO String
nTailBodyToC st funcName nparams paramVars label expr
  -- Tail call: deep-copy args, reset arena, copy to arena, goto
  | Just args <- matchCallChain funcName expr
  , length args == nparams = do
    argCs <- mapM (nExprToC st) args
    cid <- freshId st
    -- New values go into temporaries before any parameter changes (they
    -- may read the old ones). Those that may collect (mayCollect) come first,
    -- rooted while a later one may still collect; a parameter passed on
    -- unchanged needs nothing.
    let slots = [ (i, "_tc_" ++ show cid ++ "_" ++ show i, pv, ac, mayCollect st a)
                | (i, pv, ac, a) <- zip4 [0 :: Int ..] paramVars argCs args, ac /= pv ]
        gcSlots = [x | x@(_, _, _, _, True) <- slots]
        plainSlots = [x | x@(_, _, _, _, False) <- slots]
        nRoots = max 0 (length gcSlots - 1)
        gcDecls = concat [ "MiVal " ++ tv ++ " = " ++ ac ++ "; " ++
                           (if k < nRoots then "mi_gc_root_push(&" ++ tv ++ "); " else "")
                         | (k, (_, tv, _, ac, _)) <- zip [0 :: Int ..] gcSlots ]
        -- (a plain value reading no parameter that changes here is assigned
        -- directly, after the others)
        changed = [pv | (_, _, pv, _, _) <- slots]
        direct (_, _, _, ac, _) = not (any (`mentionsCVar` ac) changed)
        viaTmp = [x | x <- plainSlots, not (direct x)]
        plainDecls = concat [ "MiVal " ++ tv ++ " = " ++ ac ++ "; " | (_, tv, _, ac, _) <- viaTmp ]
        rootPop = if nRoots > 0 then "mi_gc_root_count -= " ++ show nRoots ++ "; " else ""
        assignments = concat [ pv ++ " = " ++ tv ++ "; " | (_, tv, pv, _, _) <- gcSlots ++ viaTmp ]
                   ++ concat [ pv ++ " = " ++ ac ++ "; " | x@(_, _, pv, ac, _) <- plainSlots, direct x ]
    pure $ "({ " ++ gcDecls ++ plainDecls ++ rootPop ++ assignments ++
           "goto " ++ label ++ "; mi_int(0); })"

nTailBodyToC st funcName nparams paramVars label (Case scrut alts)
  | Just plan <- byteCase st scrut alts =
    byteCaseToC st (\s e -> nTailBodyToC s funcName nparams paramVars label e) plan
nTailBodyToC st funcName nparams paramVars label (Case scrut alts) = do
  -- Detect truthiness pattern in tail position too
  case matchTruthiness scrut alts of
    Just (cond, thenBr, elseBr) -> do
      condC <- emitCondCheck st cond
      thenC <- nTailBodyToC st funcName nparams paramVars label thenBr
      elseC <- nTailBodyToC st funcName nparams paramVars label elseBr
      pure $ "(" ++ condC ++ " ? " ++ thenC ++ " : " ++ elseC ++ ")"
    Nothing -> do
      sc <- nExprToC st scrut
      cid <- freshId st
      let scrutVar = "_cs_" ++ show cid
      altCodes <- mapM (nTailAltToC st funcName nparams paramVars label scrutVar) alts
      -- the scrutinee may be a lazy value (e.g. the tail of `Cons x ~rest`).
      -- Rooted as in nExprToC; a tail call's goto leaves the root pushed,
      -- and the loop head resets the root count.
      if any (\(Alt _ g b) -> mayTriggerGC b || maybe False mayTriggerGC g) alts
        then pure $ "({ MiVal " ++ scrutVar ++ " = mi_whnf(" ++ sc ++ "); " ++
             "int " ++ scrutVar ++ "_rc = mi_gc_root_count; mi_gc_root_push(&" ++ scrutVar ++ "); " ++
             "MiVal " ++ scrutVar ++ "_v = " ++ buildTernaryChain altCodes ++ "; " ++
             "mi_gc_root_count = " ++ scrutVar ++ "_rc; " ++ scrutVar ++ "_v; })"
        else pure $ "({ MiVal " ++ scrutVar ++ " = mi_whnf(" ++ sc ++ "); " ++
             buildTernaryChain altCodes ++ "; })"

nTailBodyToC st funcName nparams paramVars label (With body bindings) = do
  let runtimeBs = filter (not . skipBinding) bindings
  if null runtimeBs
    then nTailBodyToC st funcName nparams paramVars label body
    else do
      (bindDecls, newScope, typedSt) <- emitBindings (withLocal body runtimeBs st) runtimeBs
      let bodyScope = enterBindings typedSt newScope
      bodyC <- nTailBodyToC bodyScope funcName nparams paramVars label body
      pure $ "({ " ++ concat bindDecls ++ bodyC ++ "; })"

-- Non-tail position: use normal code generation
nTailBodyToC st _ _ _ _ expr = nExprToC st expr

-- | Like nAltToC but compiles bodies in tail-call mode
nTailAltToC :: NCGState -> Text -> Int -> [String] -> String -> String -> Alt -> IO (String, String)
nTailAltToC st funcName nparams paramVars label scrutVar (Alt pat guard body) = do
  (cond, bindings) <- patternToC st scrutVar pat
  let newScope = Map.fromList [(T.pack k, v) | (k, v) <- bindings]
      bodyScope = withScope st newScope
  bodyC <- nTailBodyToC bodyScope funcName nparams paramVars label body
  case guard of
    Nothing -> pure (cond, bodyC)
    Just g -> do
      guardC <- nExprToC bodyScope g
      pure ("(" ++ cond ++ " && mi_truthy(" ++ guardC ++ "))", bodyC)

-- ── Binding Emission ───────────────────────────────────────────────

-- | Emit C declarations for a list of bindings, returning the decl strings,
--   a scope map of the new variable names, and the updated type knowledge.
-- | Expressions with more nodes than this are compiled as separate C
-- functions when they are a block's binding (see emitBindings)
splitThreshold :: Int
splitThreshold = 600

-- | Whether an expression has more than n nodes (stops counting there)
exprSizeOver :: Int -> Expr -> Bool
exprSizeOver n e0 = go [e0] 0
  where
    go [] k = k > n
    go (e : es) k
      | k > n = True
      | otherwise = go (exprChildren e ++ es) (k + 1)

isLamE :: Expr -> Bool
isLamE (Lam _ _) = True
isLamE _ = False

-- | A block's body and bindings, as where its functions are called and
-- values the names in it may capture (see emitFlatFnNew's worker)
withLocal :: Expr -> [Binding] -> NCGState -> NCGState
withLocal body bs st = st
  { ncgLocalCode = body : [ foldr Lam (bindBody b) (bindParams b) | b <- bs ]
  , ncgLocalDefs = Map.union (Map.fromList [ (bindName b, bindBody b) | b <- bs, bindDomain b == Value, null (bindParams b) ])
                             (ncgLocalDefs st) }

emitBindings :: NCGState -> [Binding] -> IO ([String], Map.Map Text String, NCGState)
emitBindings st0 bindings = do
  -- (a group's registrations are its own: the table's entries for its
  -- names go back to what they were, for the top-level names they may hide)
  let names = Set.fromList (map bindName bindings)
  before <- readIORef (ncgFlatFns st0)
  r <- emitBindings0 (ncgAfterGC st0) st0 { ncgFlatFresh = Map.empty, ncgAfterGC = True } bindings
  modifyIORef (ncgFlatFns st0) (\m -> Map.union (Map.restrictKeys before names) (Map.withoutKeys m names))
  pure r

emitBindings0 :: Bool -> NCGState -> [Binding] -> IO ([String], Map.Map Text String, NCGState)
emitBindings0 afterGC st0 bindings = do
  let st = st0
  -- Pre-compute all binding names and cvars for self-recursive support
  -- Handle duplicate names by suffixing with unique counter
  cid <- freshId st
  let assignCVars :: [Binding] -> Set.Set Text -> [(Binding, String)] -> [(Binding, String)]
      assignCVars [] _ acc = reverse acc
      assignCVars (b:bs) seen acc =
        let name = bindName b
            baseCVar = cVarName name
            (cvar, seen') = if Set.member name seen
              then let idx = length (filter (\(b', _) -> bindName b' == name) acc) + 1
                   in (baseCVar ++ "_" ++ show cid ++ "_" ++ show idx, seen)
              else (baseCVar, Set.insert name seen)
        in assignCVars bs seen' ((b, cvar) : acc)
      bsWithCVars = assignCVars bindings Set.empty []
      bindingScope = Map.fromList [(bindName b, cv) | (b, cv) <- bsWithCVars]
      -- Detect self-recursive bindings
      selfRecNames = Set.fromList
        [ bindName b | b <- bindings
        , let bodyExpr = if null (bindParams b) then bindBody b
                         else foldr Lam (bindBody b) (bindParams b)
        , Set.member (bindName b) (exprFreeVars bodyExpr)
        ]
  -- Pre-generate flat functions for multi-arg local bindings
  -- (only for bindings that don't participate in mutual recursion)
  let bindingNames = Set.fromList [bindName b | b <- bindings]
  flatCaps <- mapM (\b -> do
    let bodyExpr = if null (bindParams b) then bindBody b
                   else foldr Lam (bindBody b) (bindParams b)
        (allParams, innerBody) = unwrapLams bodyExpr
        -- Skip if mutual recursion (body references other bindings in this group)
        bodyFvs = exprFreeVars bodyExpr
        otherBindings = Set.delete (bindName b) bindingNames
        hasMutualRefs = not (Set.null (Set.intersection bodyFvs otherBindings))
    if length allParams >= 1 && bindDomain b /= Lazy && not hasMutualRefs
      then do caps <- emitFlatFn st False (bindName b) allParams innerBody
              pure [(bindName b, caps)]
      else pure []
    ) bindings
  registered <- readIORef (ncgFlatFns st0)
  let st = st0 { ncgFlatGroup = Map.fromList (concat flatCaps)
               , ncgFlatFresh = Map.restrictKeys registered (Set.fromList (map fst (concat flatCaps))) }
  let -- Check for forward references: does any binding reference a later-defined name?
      hasForwardRef = any (\(i, b) ->
        let bodyFvs = exprFreeVars (bindBody b)
            laterNames = Set.fromList [bindName b' | (j, b') <- zip [0::Int ..] bindings, j > i]
        in not (Set.null (Set.intersection bodyFvs laterNames))
        ) (zip [0::Int ..] bindings)
      -- Also need forward decls when there are mutual references
      needForwardDecls = hasForwardRef || Set.size selfRecNames > 1
  if needForwardDecls && length bsWithCVars > 1
    then do
      -- Two-phase: forward-declare all vars, then assign
      let fwdDecls = [("MiVal " ++ cv ++ "; ") | (_, cv) <- bsWithCVars]
          -- Set forward-declared names so lambda captures can defer patches
          fwdNames = Set.fromList [bindName b | (b, _) <- bsWithCVars]
          stWithFwd = st { ncgForwardDecls = Set.union fwdNames (ncgForwardDecls st) }
          -- Separate closure bindings from non-closure bindings
          isLamBind (b, _) = case (if null (bindParams b) then bindBody b
                                   else foldr Lam (bindBody b) (bindParams b)) of
            Lam _ _ -> True
            _ -> False
          (closureBs, otherBs0) = partition isLamBind bsWithCVars
          -- (the other bindings each after those it reads as it is made:
          -- directly, or through a function of the group it calls then,
          -- init = (shapes = [cube]) after cube; else as written)
          otherBs = filter (not . isLamBind) (initOrder fst (closureBs ++ otherBs0))
      -- Clear any previous patches
      writeIORef (ncgEnvPatches st) []
      -- Process closures first
      (closureDecls, scope1, st1, patches) <- goAssign stWithFwd fwdDecls bindingScope [] selfRecNames closureBs
      -- Then process non-closures (patches are already resolved)
      (otherDecls, scope2, st2, _) <- goAssign st1 [] scope1 [] selfRecNames otherBs
      -- Order: fwdDecls + closure assignments + their patches + other
      -- assignments, each followed by the patches that capture it (a
      -- closure capturing a value of the group, f x = x + k with k = ..,
      -- gets k once k is assigned, not the empty variable before it)
      let otherCVars = Set.fromList (map snd otherBs)
          (latePatches, earlyPatches) = partition ((`Set.member` otherCVars) . fst) patches
          otherDecls' = concat [ d : [ pc | (v, pc) <- latePatches, v == cv ]
                               | (d, (_, cv)) <- zip otherDecls otherBs ]
          finalSt' = st2 { ncgForwardDecls = ncgForwardDecls st }
      pure (closureDecls ++ map snd earlyPatches ++ otherDecls', scope2, finalSt')
    else
      go st [] bindingScope selfRecNames bsWithCVars
  where
    -- Standard single-phase: declare + assign in one statement
    go curSt accDecls accScope _ [] = pure (reverse accDecls, accScope, curSt)
    go curSt accDecls accScope selfRec ((b, cvar):bs) = do
      let name = bindName b
          curScope = enterBindings curSt accScope
          curScope' = if Set.member name selfRec
            then curScope { ncgSelfNames = Set.insert name (ncgSelfNames curScope) }
            else curScope
      bodyExpr <- if null (bindParams b)
        then pure (bindBody b)
        else pure $ foldr Lam (bindBody b) (bindParams b)
      let compiledExpr = if bindDomain b == Lazy then Thunk bodyExpr else bodyExpr
          (codeSt, codeExpr) = flatBinding curScope' b compiledExpr
          -- A large eager binding is compiled as a C function of its own,
          -- called once here: C compilers take far longer on one huge
          -- function than on the same code in pieces (a test's main, with
          -- each check's library code inlined, can be half the program).
          split = bindDomain b /= Lazy && null (bindParams b) &&
                  not (Set.member name selfRec) && not (isLamE bodyExpr) &&
                  Map.notMember name (ncgFlatGroup curSt) &&
                  exprSizeOver splitThreshold bodyExpr
      code <- if split
        then do
          lamC <- nExprToC (noTail curScope') (Lam "_piece" bodyExpr)
          pure ("mi_apply(" ++ lamC ++ ", mi_int(0))")
        else nExprToC codeSt codeExpr
      let decl = if bindDomain b == Lazy
            then "MiVal " ++ cvar ++ " = " ++ code ++ "; "
            else if isNativeWHNF bodyExpr
              then "MiVal " ++ cvar ++ " = " ++ code ++ "; "
              else "MiVal " ++ cvar ++ " = mi_force(" ++ code ++ ", NULL); "
          -- Register each With binding as a GC root so it survives GC
          -- triggered by subsequent bindings or body evaluation (not
          -- needed when neither may collect)
          laterCollect = afterGC || any (\(b', _) -> null (bindParams b') && mayCollect curScope' (bindBody b')
                                                    || not (null (bindParams b'))) bs
          rootReg = if laterCollect then "mi_gc_root_push(&" ++ cvar ++ "); " else ""
      let inferredType = if bindDomain b == Lazy then NUnknown
                         else inferType curScope' bodyExpr
          nextSt = if inferredType /= NUnknown
                   then withKnownType curSt name inferredType
                   else curSt
      go nextSt ((decl ++ rootReg) : accDecls) (Map.insert name cvar accScope) selfRec bs

    -- Two-phase: vars already forward-declared, emit assignments only
    goAssign curSt accDecls accScope accPatches _ [] = pure (reverse accDecls, accScope, curSt, reverse accPatches)
    goAssign curSt accDecls accScope accPatches selfRec ((b, cvar):bs) = do
      let name = bindName b
          curScope = enterBindings curSt accScope
          curScope' = if Set.member name selfRec
            then curScope { ncgSelfNames = Set.insert name (ncgSelfNames curScope) }
            else curScope
      bodyExpr <- if null (bindParams b)
        then pure (bindBody b)
        else pure $ foldr Lam (bindBody b) (bindParams b)
      let compiledExpr = if bindDomain b == Lazy then Thunk bodyExpr else bodyExpr
      -- Snapshot patches before compilation
      patchesBefore <- readIORef (ncgEnvPatches curSt)
      let (codeSt, codeExpr) = flatBinding curScope' b compiledExpr
      code <- nExprToC codeSt codeExpr
      -- Collect new patches and associate with this binding's cvar
      patchesAfter <- readIORef (ncgEnvPatches curSt)
      writeIORef (ncgEnvPatches curSt) patchesBefore
      let newPatches = take (length patchesAfter - length patchesBefore) patchesAfter
          resolvedPatches = map (\(envType, field, val) ->
            (val, "((" ++ envType ++ " *)" ++ cvar ++ ".as.native.env)->" ++ field ++ " = " ++ val ++ "; "))
            newPatches
      let assign = if bindDomain b == Lazy
            then cvar ++ " = " ++ code ++ "; "
            else if isNativeWHNF bodyExpr
              then cvar ++ " = " ++ code ++ "; "
              else cvar ++ " = mi_force(" ++ code ++ ", NULL); "
          rootReg = "mi_gc_root_push(&" ++ cvar ++ "); "
      let inferredType = if bindDomain b == Lazy then NUnknown
                         else inferType curScope' bodyExpr
          nextSt = if inferredType /= NUnknown
                   then withKnownType curSt name inferredType
                   else curSt
      -- Remove this binding from forward-decls so later bindings capture it directly
      -- (prevents deferred patches on non-closure bindings that contain inner lambdas)
      let nextSt' = nextSt { ncgForwardDecls = Set.delete name (ncgForwardDecls nextSt) }
      goAssign nextSt' ((assign ++ rootReg) : accDecls) (Map.insert name cvar accScope) (resolvedPatches ++ accPatches) selfRec bs

-- ── Helpers ────────────────────────────────────────────────────────

-- | Operators handled by the C runtime's mi_binop
isBuiltinOp :: Text -> Bool
isBuiltinOp op = op `elem`
  [ "+", "-", "*", "/", "%", "**", "<", ">", "<=", ">=", "==", "/="
  , ":" ]

-- | Skip type/trait/doc/parse annotations and module refs
skipBinding :: Binding -> Bool
skipBinding b = bindDomain b `elem` [Type, Trait, Doc, Parse] || isModuleRef (bindName b)
  where isModuleRef n = "__mod_" `T.isPrefixOf` n && "__" `T.isSuffixOf` n

-- | Dead code elimination: compute the set of names transitively reachable
--   from a set of root names. Only emit bindings for reachable names.
reachableNames :: [Binding] -> Set.Set Text -> Set.Set Text
reachableNames bindings roots =
  let nameToFvs = Map.fromList
        [ (bindName b, bodyFvs b)
        | b <- bindings ]
      bodyFvs b =
        let body = if null (bindParams b) then bindBody b
                   else foldr Lam (bindBody b) (bindParams b)
        in exprFreeVars body
      go visited frontier
        | Set.null frontier = visited
        | otherwise =
            let newFvs = Set.unions [Map.findWithDefault Set.empty n nameToFvs | n <- Set.toList frontier]
                newNames = Set.difference newFvs visited
            in go (Set.union visited newNames) newNames
  in go roots roots

-- ── Top-Level Code Generation ──────────────────────────────────────

-- | Detect a `main` binding that takes at least one parameter.
isMainBinding :: Binding -> Bool
isMainBinding b = bindName b == "main" &&
  (not (null (bindParams b)) || isLam (bindBody b))
  where
    isLam (Lam _ _) = True
    isLam _         = False

-- | Built-in functions registered in main(), from the shared registry.
builtinEntries :: [(String, String)]
builtinEntries = [ (T.unpack n, "mi_native(" ++ cfn ++ ")") | (n, cfn) <- runtimeBuiltins ]

-- | Direct C expressions for Builtin AST nodes, bypassing scope lookup.
nativeBuiltinCExprs :: Map.Map Text String
nativeBuiltinCExprs = Map.fromList
  [ (T.pack n, v) | (n, v) <- builtinEntries ]

-- | Generate a complete C program using native code generation.
-- This emits direct
-- C function calls and local variables.
nativeCodegen :: Handle -> Set.Set Text -> Expr -> IO ()
nativeCodegen h hidden expr = do
  p <- nativeCodegenParts hidden expr
  hPutStr h (T.unpack (renderSingle p))

-- | A program's C as one file
renderSingle :: CParts -> Text
renderSingle p = T.concat
  [ T.pack runtimeSource
  , T.unlines (map T.pack (cpIncludes p))
  , if null (cpTags p) then ""
    else T.unlines (["", "// Interned record tag strings"] ++ map T.pack (cpTags p) ++ [""])
  , cpDefs p, "\n", cpMain p ]

-- | A program's C, in parts: the includes its C functions need, the
-- record tags, the definitions (functions, environment structs, globals)
-- and main
data CParts = CParts { cpIncludes :: [String], cpTags :: [String], cpDefs :: Text, cpMain :: Text }

nativeCodegenParts :: Set.Set Text -> Expr -> IO CParts
nativeCodegenParts hidden expr = do
  st <- newNCGState

  -- Register builtins in scope
  let builtinScope = Map.fromList
        [ (T.pack name, cVarName (T.pack name)) | (name, _) <- builtinEntries ]
  let st' = withScope st builtinScope

  mainCode <- case expr of
    Namespace bs -> nativeNamespaceToC st' hidden bs
    _ -> do
      code <- nExprToC st' expr
      pure $ unlines
        [ "int main(int argc, char **argv) {"
        , "  (void)argc; (void)argv;"
        , "  mi_println_val(" ++ code ++ ");"
        , "  mi_finalize_all();"
        , "  return mi_main_end(0);"
        , "}"
        ]

  incs <- readIORef (ncgIncludes st)
  tagDecls <- emitTagDecls st
  defs <- readIORef (ncgTopDefs st)
  -- (identical functions and structs, copies made by inlining, merged)
  let (defs', mainCode') = dedupeC (T.pack (unlines tagDecls)) (T.concat (reverse defs)) (T.pack mainCode)
  pure (CParts (nub (reverse incs)) tagDecls defs' mainCode')

-- | A program's C as several files compiled at once (at most n of its
-- functions' files, each about minSize characters or more): headers (the
-- runtime's declarations, and the program's), files of the program's
-- functions, and the file with main, where the runtime's larger functions
-- and the program's and the runtime's state are defined (see
-- CFFI.runtimeSplit, and MI_SHARED in the runtime). Gives the headers (by
-- file name), the functions' files, and main's.
renderSplit :: Int -> Int -> CParts -> ([(FilePath, Text)], [Text], Text)
renderSplit n minSize p =
  let items = splitItems (cpDefs p)
      -- (static inline functions, small wrappers, stay so, in the header)
      isInline it = "static inline " `T.isPrefixOf` itText it
      funs = [ it | it <- items, itKind it == KFun, not (isInline it) ]
      decls = concatMap declOf items
      program = T.unlines $
        map T.pack (cpIncludes p)
        ++ [ "", "// Interned record tag strings" ] ++ map T.pack (cpTags p)
        ++ [ "", "// The program's definitions, declared" ] ++ decls
      (rtDefs, rtDecls) = runtimeSplit
      part = "#define MI_SPLIT\n#include \"runtime.h\"\n#include \"program.h\"\n"
      files = [ part <> T.intercalate "\n" (map (unstatic . itText) grp) <> "\n" | grp <- chunk funs ]
      mainFile = T.concat [ "#define MI_SPLIT\n#define MI_SPLIT_MAIN\n", T.pack rtDefs
                          , "\n#include \"program.h\"\n", cpMain p ]
  in ([("runtime.h", T.pack rtDecls), ("program.h", program)], files, mainFile)
  where
    -- (an item's part of the header: a struct whole, a function's
    -- prototype, a global declared (defined in main's file))
    declOf it = case itKind it of
      KStruct -> [itText it]
      KFun | "static inline " `T.isPrefixOf` itText it -> [itText it]
      KFun -> [unstatic (T.stripEnd (T.dropWhileEnd (== '{') (T.stripEnd (firstLine it))) <> ";")]
      KOther -> [declLine (itText it)]
    firstLine it = T.takeWhile (/= '\n') (itText it)
    declLine l
      | Just rest <- T.stripPrefix "static const " l = "static const " <> rest
      | Just rest <- T.stripPrefix "static " l, ";" `T.isSuffixOf` T.stripEnd l =
          let (before, after) = T.breakOn "=" rest
          in if T.null after
               then if T.any (== '(') rest
                      then rest                                  -- a prototype
                      else "MI_SHARED " <> rest                  -- a global
               else if T.any (== '(') before
                      then rest                                  -- a prototype
                      else "MI_SHARED " <> T.stripEnd before <> " MI_INIT("
                             <> T.strip (T.dropWhileEnd (== ';') (T.stripEnd (T.drop 1 after))) <> ");"
      | otherwise = l
    unstatic t = fromMaybe t (T.stripPrefix "static " t)
    -- (the functions, in order, in about equal parts)
    chunk fs =
      let total = sum (map (T.length . itText) fs)
          k = max 1 (min n (total `div` max 1 minSize))
          per = total `div` k + 1
          go [] acc _ = [reverse acc | not (null acc)]
          go (f : rest) acc sz
            | sz >= per, not (null acc) = reverse acc : go (f : rest) [] 0
            | otherwise = go rest (f : acc) (sz + T.length (itText f))
      in go fs [] (0 :: Int)

-- | C source for the interpreter's FFI library: the runtime (without its
-- crash handler: the library is loaded into the compiler's process), each
-- C function as a value (`MiVal *mi_ffi_value_K(void)`, K its position in
-- the list), and the given bridge code.
ffiLibrarySource :: String -> [Expr] -> IO String
ffiLibrarySource bridge cfuns = do
  st <- newNCGState
  codes <- mapM (nExprToC st) cfuns
  incs <- readIORef (ncgIncludes st)
  tagDecls <- emitTagDecls st
  defs <- readIORef (ncgTopDefs st)
  pure $ concat
    [ "#define MI_NO_CRASH_HANDLER\n", runtimeSource, "\n"
    , unlines (nub (reverse incs)), unlines tagDecls, "\n"
    , T.unpack (T.concat (reverse defs)), "\n", bridge, "\n"
    , concat [ "BR_EXPORT MiVal *mi_ffi_value_" ++ show k ++ "(void) { return br_box(" ++ c ++ "); }\n"
             | (k, c) <- zip [0 :: Int ..] codes ]
    ]

-- | Generate main() for a top-level Namespace (list of bindings)
nativeNamespaceToC :: NCGState -> Set.Set Text -> [Binding] -> IO String
nativeNamespaceToC st hidden allBindings = do
  let runtimeBs = filter (not . skipBinding) allBindings
      hasMainWithArg = any isMainBinding runtimeBs
      -- Dead code elimination: only emit bindings reachable from roots
      roots = if hasMainWithArg
              then Set.singleton "main"
              else Set.fromList [bindName b | b <- runtimeBs,
                                 not (Set.member (bindName b) hidden)]
      reachable = reachableNames runtimeBs roots
      -- Only include builtins that are reachable (referenced by live code)
      liveBuiltinEntries = [(n, v) | (n, v) <- builtinEntries,
                            Set.member (T.pack n) reachable]
      liveBuiltinNames = [T.pack n | (n, _) <- liveBuiltinEntries]
      liveBs = filter (\b -> Set.member (bindName b) reachable) runtimeBs
  ref <- newIORef ""
  let emit s = modifyIORef ref (++ s)

  -- Pre-declare live namespace bindings + builtins as static globals
  let allNames = [bindName b | b <- liveBs]
      allGlobalNames = Set.fromList (allNames ++ liveBuiltinNames)
      globalScope = Map.fromList $
            [(name, cVarName name) | name <- allNames] ++
            [(T.pack n, cVarName (T.pack n)) | (n, _) <- liveBuiltinEntries] ++
            (if not hasMainWithArg then [("world", cVarName "world")] else [])
      stG = withGlobals (withScope st globalScope) allGlobalNames
  -- (after the global scope: withScope drops names it binds)
  let directNames = Set.fromList [n | (n, _, _) <- runtimeDirect]
      aliasStep m = Map.union m $ Map.fromList
        [ (bindName b, t) | b <- liveBs, null (bindParams b), bindDomain b == Value
        , Just t <- [case bindBody b of
                       Builtin x | Set.member x directNames -> Just x
                       Name x -> Map.lookup x m
                       _ -> Nothing] ]
      fixAliases m = let m' = aliasStep m in if Map.size m' == Map.size m then m else fixAliases m'
      -- (a name the program binds to something else is its own: a
      -- function unpack of its own is not the builtin unpack)
      ownNames = Set.fromList [ bindName b | b <- liveBs, case bindBody b of { Builtin _ -> False; _ -> True } ]
      aliases = fixAliases (Map.fromList [ (T.pack n, T.pack n) | (n, _) <- liveBuiltinEntries
                                         , Set.member (T.pack n) directNames
                                         , not (Set.member (T.pack n) ownNames) ])
  -- (workers may compute builtins: planned with the names that are one)
  workers <- planWorkers stG { ncgBuiltinAlias = aliases } Map.empty
    -- (a worker's values are numbers: an extended operator in it is the
    -- primitive, see opOrView)
    [ (bindName b, ps, opOrToBinOp inner) | b <- liveBs, bindDomain b /= Lazy
    , let (ps, inner) = unwrapLams (foldr Lam (bindBody b) (bindParams b)) ]
    Map.empty [ foldr Lam (bindBody b) (bindParams b) | b <- liveBs ]
  let st' = stG { ncgWorkers = workers, ncgBuiltinAlias = aliases }

  -- Emit static global declarations for all namespace bindings
  addTopDef st $ unlines $
    ["// Static globals for namespace bindings"] ++
    ["static MiVal " ++ cVarName name ++ ";" | name <- allNames,
     not (Set.member name (Set.fromList liveBuiltinNames))]

  -- Builtins are also static globals
  addTopDef st $ unlines $
    ["// Static globals for builtins"] ++
    ["static MiVal " ++ cVarName (T.pack n) ++ ";" | (n, _) <- liveBuiltinEntries]

  if not hasMainWithArg
    then addTopDef st "static MiVal _v_world;\n"
    else pure ()

  emit "int main(int argc, char **argv) {\n"
  emit "  (void)argc; (void)argv;\n"

  -- Initialize builtins
  emit "  // Built-in functions\n"
  mapM_ (\(name, val) -> do
    emit $ "  " ++ cVarName (T.pack name) ++ " = " ++ val ++ ";\n"
    ) liveBuiltinEntries
  emit "\n"

  -- Register all static globals as GC roots for arena value collection
  emit "  // Register GC roots\n"
  mapM_ (\name ->
    emit $ "  mi_gc_register_global(&" ++ cVarName name ++ ");\n"
    ) [name | name <- allNames, not (Set.member name (Set.fromList liveBuiltinNames))]
  mapM_ (\(name, _) ->
    emit $ "  mi_gc_register_global(&" ++ cVarName (T.pack name) ++ ");\n"
    ) liveBuiltinEntries
  when (not hasMainWithArg) $
    emit "  mi_gc_register_global(&_v_world);\n"
  emit "\n"

  if not hasMainWithArg
    then emit "  _v_world = mi_build_world(argc, argv);\n\n"
    else pure ()

  -- Emit user bindings (all assignments, no declarations)
  -- Track inferred types as we process each binding for type propagation
  -- Pre-generate flat functions for multi-arg top-level bindings
  topFlat <- mapM (\b -> do
    let bodyExpr = if null (bindParams b) then bindBody b
                   else foldr Lam (bindBody b) (bindParams b)
        (allParams, _innerBody) = unwrapLams bodyExpr
    if length allParams >= 1 && bindDomain b /= Lazy
      then do caps <- emitFlatFn st' True (bindName b) allParams _innerBody
              pure [(bindName b, caps)]
      else pure []
    ) liveBs
  let topFlatGroup = Map.fromList (concat topFlat)
  emit "  // User bindings\n"
  let emitBinding curSt b = do
        let name = bindName b
            cvar = cVarName name
        bodyExpr <- if null (bindParams b)
          then pure (bindBody b)
          else pure $ foldr Lam (bindBody b) (bindParams b)
        -- Lazy bindings: wrap body in Thunk to defer evaluation
        let compiledExpr = if bindDomain b == Lazy then Thunk bodyExpr else bodyExpr
            (codeSt, codeExpr) = flatBinding curSt { ncgFlatGroup = topFlatGroup } b compiledExpr
        code <- nExprToC codeSt codeExpr
        -- Value bindings: force (no-op for non-thunks, evaluates deferred thunks)
        let forceCode = if bindDomain b == Lazy then code
                        else "mi_force(" ++ code ++ ", NULL)"
        emit $ "  " ++ cvar ++ " = " ++ forceCode ++ ";\n"
        -- Propagate inferred type (skip lazy bindings — they're thunks at runtime)
        let inferredType = if bindDomain b == Lazy then NUnknown
                           else inferType curSt bodyExpr
        pure $ if inferredType /= NUnknown
               then withKnownType curSt name inferredType
               else curSt
  foldM_ (\curSt b -> emitBinding curSt b) st' liveBs


  emit "\n"
  if hasMainWithArg
    then do
      emit $ "  MiVal _world = mi_build_world(argc, argv);\n"
      emit $ "  MiVal _result = mi_apply(" ++ cVarName "main" ++ ", _world);\n"
      emit "  mi_finalize_all();\n"
      emit "  return mi_main_end((_result.type == MI_INT) ? (int)_result.as.i : 0);\n"
      emit "}\n"
    else do
      mapM_ (\b -> do
        let name = bindName b
            cvar = cVarName name
        if Set.member name hidden
          then pure ()
          else emit $ "  printf(\"" ++ T.unpack name ++ " = \"); mi_print_val(" ++ cvar ++ "); printf(\"\\n\");\n"
        ) liveBs
      emit "  mi_finalize_all();\n"
      emit "  return mi_main_end(0);\n"
      emit "}\n"

  readIORef ref

longListMin :: Int
longListMin = 16

-- | The elements of a run of Cons records (and list literals), and what
-- ends it.
consChain :: Expr -> Maybe ([Expr], Expr)
consChain = go []
  where
    go acc (Record "Cons" bs)
      | [h, t] <- [b | b <- bs, not (skipBinding b)]
      , bindName h == "head", bindName t == "tail", null (bindParams h), null (bindParams t)
      = go (bindBody h : acc) (bindBody t)
    go acc (ListLit es) = Just (reverse acc ++ es, Record "Nil" [])
    go acc end | null acc = Nothing
               | otherwise = Just (reverse acc, end)

longListToC :: NCGState -> [Expr] -> Expr -> IO String
longListToC st elems end = do
  tagVar <- internTag st "Cons"
  namesArr <- internShape st ["head", "tail"]
  endC <- nExprToC st end
  let n = length elems
      ints = [i | IntLit i <- elems, i <= 9223372036854775807, i >= (-9223372036854775808)]
      strs = [t | StringLit t <- elems]
  if length ints == n then
    pure $ "({ static const int64_t _li[] = {" ++ intercalate ", " (map cIntLit ints) ++ "}; " ++
           "mi_list_of_ints(_li, " ++ show n ++ ", " ++ endC ++ ", " ++ tagVar ++ ", " ++ namesArr ++ "); })"
  else if length strs == n then
    pure $ "({ static const char *const _ls[] = {" ++ intercalate ", " (map (cStringLit . T.unpack) strs) ++ "}; " ++
           "static const int _ll[] = {" ++ intercalate ", " (map (show . BS.length . TE.encodeUtf8) strs) ++ "}; " ++
           "mi_list_of_strs(_ls, _ll, " ++ show n ++ ", " ++ endC ++ ", " ++ tagVar ++ ", " ++ namesArr ++ "); })"
  else do
    elemCs <- mapM (nExprToC st) (reverse elems)
    k <- freshId st
    let lt = "_lt_" ++ show k
        le = "_le_" ++ show k
        lr = "_lr_" ++ show k
    pure $ "({ int " ++ lr ++ " = mi_gc_root_count; MiVal " ++ lt ++ " = " ++ endC ++ "; mi_gc_root_push(&" ++ lt ++ "); " ++
           "MiVal " ++ le ++ " = mi_int(0); mi_gc_root_push(&" ++ le ++ "); " ++
           concat [ le ++ " = " ++ c ++ "; " ++ lt ++ " = mi_make_rec_s(" ++ tagVar ++ ", 2, " ++ namesArr ++
                    ", (MiVal[]){" ++ le ++ ", " ++ lt ++ "}); "
                  | c <- elemCs ] ++
           "mi_gc_root_count = " ++ lr ++ "; " ++ lt ++ "; })"

-- | A call of a runtime builtin (by a name that is one here): the builtin
-- and the arguments.
builtinCall :: NCGState -> Expr -> Maybe (Text, [Expr])
builtinCall st = go []
  where
    go args (App f x) = go (x : args) f
    go args (Name n) | not (null args), Just b <- Map.lookup n (ncgBuiltinAlias st) = Just (b, args)
    go args (Builtin b) | not (null args) = Just (b, args)
    go _ _ = Nothing

directBuiltins :: Map.Map Text (Int, String)
directBuiltins = Map.fromList [ (n, (a, c)) | (n, a, c) <- runtimeDirect ]

-- | Whether evaluating an expression may collect: mayTriggerGC, and also
-- arithmetic whose operands' types are not known, which forces them (a lazy
-- value's thunk runs code of its own).
mayCollect :: NCGState -> Expr -> Bool
mayCollect st e = case e of
  IntLit _ -> False
  FloatLit _ -> False
  StringLit _ -> False
  SizedInt {} -> False
  SizedFloat {} -> False
  Name _ -> False
  Record _ bs -> any (mayCollect st . bindBody) bs
  BinOp op l r | isBuiltinOp op, inferType st l /= NUnknown, inferType st r /= NUnknown ->
    mayCollect st l || mayCollect st r
  _ -> True

-- | A call's arguments, evaluated in order where that matters. When one
-- makes a call (collections happen at loops' heads), each argument that may
-- collect (see mayCollect) is computed first into a temporary, and the ones
-- before the last such stay roots until the call, as a collection may move
-- what they point to. The rest (variables, literals) are written into the
-- call itself: once the temporaries are made nothing collects.
seqArgs :: NCGState -> [Expr] -> [String] -> ([String] -> String) -> IO String
seqArgs st args argCs call
  | length (filter mayTriggerGC args) == 0 || length args == 1 = pure (call argCs)
  | otherwise = do
      let gcIdx = [i | (i, a) <- zip [0 :: Int ..] args, mayCollect st a]
          lastGc = last gcIdx
      tmps <- mapM (\(i, c) -> if i `elem` gcIdx
                                 then (\tid -> Just ("_a_" ++ show tid, c)) <$> freshId st
                                 else pure Nothing) (zip [0 ..] argCs)
      let stmts = concat [ "MiVal " ++ tv ++ " = " ++ c ++ "; " ++
                           (if i /= lastGc then "mi_gc_root_push(&" ++ tv ++ "); " else "")
                         | (i, Just (tv, c)) <- zip [0 ..] tmps ]
          nRoots = length gcIdx - 1
          vs = [maybe c fst t | (c, t) <- zip argCs tmps]
      pure $ "({ " ++ stmts ++ (if nRoots > 0 then "mi_gc_root_count -= " ++ show nRoots ++ "; " else "")
             ++ call vs ++ "; })"

-- | A match on byteAt s i (default 0 (byteAt s i), inlined, is how programs
-- read bytes): its string and index, the body for Nothing, and the body for
-- Just with the name its value is bound to. Alternatives for other
-- constructors can never match; a pattern binding the whole Maybe, a guard
-- or a literal leaves the match to the general code.
byteCase :: NCGState -> Expr -> [Alt] -> Maybe (Expr, Expr, Maybe Expr, Maybe (Maybe Text, Expr))
byteCase st scrut alts
  | Just ("byteAt", [str, idx]) <- builtinCall st scrut
  , all (\(Alt _ g _) -> g == Nothing) alts
  = go alts Nothing Nothing >>= \(n, j) -> Just (str, idx, n, j)
  | otherwise = Nothing
  where
    go [] n j = Just (n, j)
    go (Alt p _ b : rest) n j = case p of
      PWild -> go rest (Just (maybe b id n)) (Just (maybe (Nothing, b) id j))
      PRec "Nothing" [] -> go rest (Just (maybe b id n)) j
      PRec "Just" [] -> go rest n (Just (maybe (Nothing, b) id j))
      PRec "Just" [(_, PWild)] -> go rest n (Just (maybe (Nothing, b) id j))
      PRec "Just" [(_, PVar v)] -> go rest n (Just (maybe (Just v, b) id j))
      PRec t _ | t `notElem` ["Just", "Nothing"] -> go rest n j
      PList _ _ -> go rest n j
      _ -> Nothing

byteCaseToC :: NCGState -> (NCGState -> Expr -> IO String)
            -> (Expr, Expr, Maybe Expr, Maybe (Maybe Text, Expr)) -> IO String
byteCaseToC st body (str, idx, nothingB, justB) = do
  sc <- nExprToC (noTail st) str
  ic <- nExprToC (noTail st) idx
  call <- seqArgs (noTail st) [str, idx] [sc, ic] $ \vs ->
    "mi_byte_index(" ++ intercalate ", " vs ++ ")"
  k <- freshId st
  let kv = "_bk_" ++ show k
      noMatch = "(mi_error(NULL, \"match: no matching pattern\"), mi_int(0))"
  nc <- maybe (pure noMatch) (body st) nothingB
  jc <- case justB of
    Nothing -> pure noMatch
    Just (Nothing, b) -> body st b
    Just (Just v, b) -> do
      let vc = "_bv_" ++ show k
          st' = withKnownType (withScope st (Map.singleton v vc)) v NInt
      bc <- body st' b
      pure $ "({ MiVal " ++ vc ++ " = mi_int(" ++ kv ++ "); " ++ bc ++ "; })"
  pure $ "({ int64_t " ++ kv ++ " = " ++ call ++ "; " ++ kv ++ " < 0 ? " ++ nc ++ " : " ++ jc ++ "; })"

-- | Whether C code mentions the identifier v (not as part of a longer one).
mentionsCVar :: String -> String -> Bool
mentionsCVar v = go ' '
  where
    n = length v
    isId c = isAlphaNum c || c == '_'
    go _ [] = False
    go prev str@(c:rest)
      | not (isId prev), v `isPrefixOf` str, not (isId (headOr ' ' (drop n str))) = True
      | otherwise = go c rest
    headOr d xs = case xs of (x:_) -> x; [] -> d
