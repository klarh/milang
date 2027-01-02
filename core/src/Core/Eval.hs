{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | The interpreter: "milang run --interpret" evaluates the reduced program
-- here instead of compiling it to C.
--
-- It runs exactly what the native backend would compile (the output of
-- reduction and optimisation), and all primitive operations come from
-- "Core.Prim", the same definitions the reducer folds constants with.
--
-- The program is first translated into Haskell closures with every
-- variable resolved to a slot in an environment frame, so evaluation does
-- no name lookups.
module Core.Eval
  ( runInterpreted
  , FFIHooks(..), noFFI
  , applyValue, reportError
  , evalClosed
  , runMainValue, showValue, deepForce
  ) where

import Control.Exception
import Control.Monad (forM_, when, unless)
import Control.Concurrent (forkIOWithUnmask, myThreadId, throwTo, threadDelay, ThreadId)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import qualified Data.Sequence as Seq
import GHC.Conc (setAllocationCounter, getAllocationCounter, enableAllocationLimit, disableAllocationLimit)
import Data.Int (Int64)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isUpper)
import Data.IORef
import Data.List (foldl', nub, sort)
import Data.Graph (stronglyConnComp, flattenSCC)
import qualified Data.IntMap.Strict as IntMap
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Float (float2Double)
import qualified Data.Text.Encoding.Error as TEE
import GHC.IOArray (IOArray, newIOArray, unsafeReadIOArray, unsafeWriteIOArray)
import System.Directory (doesPathExist, doesDirectoryExist, removeFile, removeDirectory)
import System.Environment (lookupEnv)
import System.Exit
import System.IO
import System.Process (readCreateProcessWithExitCode, shell)
import qualified System.Info

import Foreign.Ptr (Ptr, nullPtr, plusPtr, castPtr)
import Data.Word (Word8)
import qualified Data.ByteString.Unsafe as BSU
import Foreign.Marshal.Utils (copyBytes)

import Core.Prim
import Core.Sys
import GHC.IO.Exception (IOException(..), IOErrorType(..))
import Foreign.C.Error (Errno(..), eNOENT, eACCES, eISDIR)
import Core.Syntax
import Core.Value

-- ── Errors ──────────────────────────────────────────────────────────

-- | A runtime error raised in a known function: message, function label.
data ErrorIn = ErrorIn Text Text deriving Show
instance Exception ErrorIn

-- | Raise an error from compiled code.
throwIn :: Text -> Text -> IO a
throwIn label msg = throwIO (ErrorIn msg label)

-- | Attach the current function to errors raised by a primitive.
inFn :: Text -> IO a -> IO a
inFn label act = act `catch` \(MiError msg) -> throwIn label msg

-- ── Environments ────────────────────────────────────────────────────

-- | Runtime environment: a chain of frames.  A lambda's frame holds its
-- argument; a block's frame (bindings, pattern variables) holds slots.
data Env = Top | F1 Value Env | FN !(IOArray Int Value) Env

-- | Compile-time shape of the environment.
data SFrame = S1 !Text | SN !(Map.Map Text Int)
type Scope = [SFrame]

-- | Where a variable lives: frames to skip, and the slot in a block frame.
data Loc = Loc !Int !(Maybe Int)

resolve :: Scope -> Text -> Maybe Loc
resolve = go 0
  where
    go _ [] _ = Nothing
    go !d (S1 n : rest) x
      | n == x = Just (Loc d Nothing)
      | otherwise = go (d + 1) rest x
    go !d (SN m : rest) x = case Map.lookup x m of
      Just i -> Just (Loc d (Just i))
      Nothing -> go (d + 1) rest x

frameAt :: Int -> Env -> Env
frameAt 0 e = e
frameAt n (F1 _ p) = frameAt (n - 1) p
frameAt n (FN _ p) = frameAt (n - 1) p
frameAt _ Top = Top

-- | Slots of a block frame start out holding this marker (C looks a name up
-- in outer frames while its binding hasn't been evaluated yet; so do we).
uninit :: Value
uninit = VExt "uninitialized" nullPtr nullPtr

isUninit :: Value -> Bool
isUninit (VExt "uninitialized" _ _) = True
isUninit _ = False

-- ── Hooks ───────────────────────────────────────────────────────────

-- | The C FFI, when the program uses it (see "Core.FFIBridge").
data FFIHooks = FFIHooks
  { ffiFunction :: Expr -> IO (Maybe Value)   -- ^ a CFunction node as a value
  , ffiGcManage :: Maybe Value                -- ^ the gc_manage builtin
  , ffiFinish   :: IO ()                      -- ^ at normal exit: run the
                                              --   managed pointers' finalizers
  }

noFFI :: FFIHooks
noFFI = FFIHooks (\_ -> pure Nothing) Nothing (pure ())

-- ── Compilation to closures ─────────────────────────────────────────

type Code = Env -> IO Value

data Ctx = Ctx
  { cxLabel   :: !Text          -- ^ innermost named function (for errors)
  , cxGlobals :: Map.Map Text Value
  , cxFFI     :: FFIHooks
  , cxFFIVals :: IORef (Map.Map Text Value)
  }

-- | Labels for error messages: "name (file:line:col)".
bindLabel :: Binding -> Text
bindLabel b = case bindPos b of
  Just (SrcPos f l c) -> T.concat [bindName b, " (", T.pack f, ":", tshow l, ":", tshow c, ")"]
  Nothing -> bindName b

tshow :: Show a => a -> Text
tshow = T.pack . show

-- | Bindings that exist at runtime.
runtimeBindings :: [Binding] -> [Binding]
runtimeBindings = filter keep
  where
    keep b = not (skipDomain (bindDomain b)) && not (isModuleRef (bindName b))
    skipDomain d = d `elem` [Type, Trait, Doc, Parse]
    isModuleRef n = "__mod_" `T.isPrefixOf` n && "__" `T.isSuffixOf` n

bindingExpr :: Binding -> Expr
bindingExpr b = foldr Lam (bindBody b) (bindParams b)

compile :: Ctx -> Scope -> Expr -> Code
compile cx sc expr = case expr of
  IntLit n -> constant (VInt n)
  FloatLit d -> constant (VFloat d)
  SizedInt n w s -> constant (if w == 0 then VInt n else wrapSized (fromIntegral w) s n)
  SizedFloat d w -> constant (if w == 32 then VFloat32 (realToFrac d) else VFloat d)
  StringLit s -> constant (VStr (TE.encodeUtf8 s))
  Name n -> compileName cx sc n
  Builtin n -> case Map.lookup n (cxGlobals cx) of
    Just v -> constant v
    -- (an operator's primitive: not a definition extending it in scope,
    -- whose fallback this is)
    Nothing | n `elem` binopNames -> constant (primOp (cxLabel cx) n)
    Nothing -> compileName cx sc n

  BinOp op l r
    | op `elem` binopNames ->
        let lc = compile cx sc l; rc = compile cx sc r; lbl = cxLabel cx
        in \env -> do
          a <- lc env >>= forceV
          b <- rc env >>= forceV
          inFn lbl (binop op a b)
    | otherwise -> compile cx sc (App (App (Name op) l) r)

  -- (an extended operator: the primitive for numbers, see opOrView)
  App _ _ | Just (op, g, l, r) <- opOrView expr ->
    let gc = compile cx sc g; lc = compile cx sc l; rc = compile cx sc r; lbl = cxLabel cx
        isNum v = case v of
          VInt _ -> True; VFloat _ -> True; VFloat32 _ -> True; VSized {} -> True
          _ -> False
    in \env -> do
      a <- lc env >>= forceV
      b <- rc env >>= forceV
      if isNum a && isNum b then inFn lbl (binop op a b) else do
        gv <- gc env
        ga <- applyValue gv a
        applyValue ga b

  App f x ->
    let fc = compile cx sc f; xc = compile cx sc x; lbl = cxLabel cx
    in \env -> do
      fv <- fc env >>= forceV
      case fv of
        -- a quoted parameter (if's branches, &&'s right operand) gets its
        -- argument unevaluated
        VQFun _ g -> newIORef (Pending (xc env)) >>= g . VThunk
        _ -> do
          xv <- xc env
          applyIn lbl fv xv

  Lam p body
    | isQuotedParam p ->
        let bc = compile cx (S1 (lamParamName p) : sc) body
        in \env -> pure (VQFun (cxLabel cx) (\x -> bc (F1 x env)))
    | otherwise ->
        let bc = compile cx (S1 p : sc) body
            lbl = cxLabel cx
        in \env -> pure (VFun lbl (\x -> bc (F1 x env)) (Just (FunSrc expr (capturedIn sc env))))

  With body bs -> compileBlock cx sc (runtimeBindings bs) $ \sc' ->
    let bc = compile cx sc' body in \env' _ -> bc env'

  Namespace bs ->
    let rbs = runtimeBindings bs
        slotOf = lastIndex rbs
    in compileBlock cx sc rbs $ \_ -> \_ slots -> do
         -- the module record: every binding's value (lazy ones as thunks),
         -- not the compiler's copies of the prelude's (_S<n>_truthy)
         fs <- mapM (\b -> (,) (bindName b) <$> unsafeReadIOArray slots (slotOf Map.! bindName b))
                 [ b | b <- rbs, stripShadowPrefix (bindName b) == bindName b ]
         pure (VRec "_module_" fs)

  Record tag bs ->
    let fcs = [(bindName b, compile (withLabel cx b) sc (bindingExpr b)) | b <- runtimeBindings bs]
    in \env -> do
      fs <- mapM (\(n, c) -> (,) n <$> c env) fcs
      pure (VRec tag fs)

  FieldAccess e field ->
    let ec = compile cx sc e; lbl = cxLabel cx
    in \env -> do
      v <- ec env >>= forceV
      fieldOf lbl v field

  -- `if`, once the prelude's truthy is inlined: a single truthiness test
  Case scrut alts | Just (c, t, e) <- isIfCase scrut alts ->
    let cc = compile cx sc c; tc = compile cx sc t; ec = compile cx sc e
    in \env -> do
      b <- cc env >>= truthy
      if b then tc env else ec env

  Case scrut alts ->
    let sc' = compile cx sc scrut
        acs = map (compileAlt cx sc) alts
        lbl = cxLabel cx
    in \env -> do
      v <- sc' env >>= forceV
      let try [] = throwIn lbl "match: no matching pattern"
          try (a : rest) = do
            r <- a env v
            case r of
              Just act -> act
              Nothing -> try rest
      try acs

  Thunk body ->
    let bc = compile cx sc body
    in \env -> VThunk <$> newIORef (Pending (bc env))

  ListLit es -> compile cx sc (foldr (\h t -> Record "Cons" [mkBind "head" h, mkBind "tail" t]) (Record "Nil" []) es)

  Error msg -> let lbl = cxLabel cx in \_ -> throwIn lbl msg
  Import path -> constant (VStr (TE.encodeUtf8 ("unresolved import: " <> path)))
  Quote e -> compile cx sc e
  Splice e -> compile cx sc e

  CFunction {} ->
    let lbl = cxLabel cx
        key = T.pack (show expr)
    in \_ -> do
      cache <- readIORef (cxFFIVals cx)
      case Map.lookup key cache of
        Just v -> pure v
        Nothing -> do
          mv <- ffiFunction (cxFFI cx) expr
          case mv of
            Just v -> modifyIORef' (cxFFIVals cx) (Map.insert key v) >> pure v
            Nothing -> throwIn lbl "C functions are not available in this interpreter session"
  where
    constant v = \_ -> pure v

-- | Each name's slot in a block: a repeated name shares one slot (the later
-- binding overwrites it, as in the C runtime's environments).
lastIndex :: [Binding] -> Map.Map Text Int
lastIndex bs = Map.fromList (zip (map bindName bs) [0 :: Int ..])

withLabel :: Ctx -> Binding -> Ctx
withLabel cx b
  -- (compiler-made names: keep the enclosing function's label)
  | bindPos b == Nothing || "_stmt_" `T.isPrefixOf` bindName b = cx
  | otherwise = cx { cxLabel = bindLabel b }

-- | A variable reference.
compileName :: Ctx -> Scope -> Text -> Code
compileName cx sc n
  | "__mod_" `T.isPrefixOf` n && "__" `T.isSuffixOf` n = \_ -> pure (VStr "<closure>")
  | otherwise = case resolve sc n of
      Just (Loc d Nothing) -> \env -> case frameAt d env of
        F1 v _ -> pure v
        _ -> throwIn lbl "internal error: bad frame"
      Just (Loc d (Just i)) ->
        -- outer resolution, for reads before the binding is evaluated
        let outer = compileName cx (drop (d + 1) sc) n
        in \env -> case frameAt d env of
          FN slots _ -> do
            v <- unsafeReadIOArray slots i
            if isUninit v then outer (frameAt (d + 1) env) else pure v
          _ -> throwIn lbl "internal error: bad frame"
      Nothing -> case Map.lookup n (cxGlobals cx) of
        Just v -> \_ -> pure v
        Nothing
          | Just (c, _) <- T.uncons n, isUpper c -> \_ -> pure (VRec n [])
          -- (an operator not defined here is the primitive, as in the
          -- reducer: (+) given as a function, an extension's fallback)
          | n `elem` binopNames -> \_ -> pure (primOp lbl n)
          -- (reflect left to run time: in a function that was not inlined)
          | n `elem` ["reflect", "reflectWith"] -> \_ -> throwIn lbl "reflect needs a function known at compile time (a function defined by name, as at the top level, not a value computed at run time)"
          | otherwise -> \_ -> throwIn lbl ("unbound variable: " <> n)
  where lbl = cxLabel cx

-- | Where a name a lambda uses lives (see FunSrc): the outermost frame is
-- the block of definitions an evaluated expression was given.
capturedIn :: Scope -> Env -> Text -> IO (Maybe (Maybe Value))
capturedIn sc env n = case resolve sc n of
  Nothing -> pure Nothing
  Just (Loc d slot)
    | d == length sc - 1 -> pure (Just Nothing)
    | otherwise -> case (frameAt d env, slot) of
        (F1 v _, Nothing) -> pure (Just (Just v))
        (FN slots _, Just i) -> Just . Just <$> unsafeReadIOArray slots i
        _ -> pure (Just (Just uninit))

-- | An operator's primitive, as a function of its two operands
primOp :: Text -> Text -> Value
primOp lbl n = VBuiltin n (\a -> pure (VBuiltin n (\b -> inFn lbl (binop n a b))))

-- | A block of bindings (With / Namespace): a frame with a slot per name,
-- evaluated in order; lazy bindings become thunks.  Later bindings and
-- closures see every slot (recursion).
compileBlock :: Ctx -> Scope -> [Binding]
             -> (Scope -> Env -> IOArray Int Value -> IO Value) -> Code
compileBlock cx sc bs0 bodyK =
  -- (slots where the bindings are written, as callers read them; run in
  -- dependencyOrder)
  let bs = dependencyOrder bs0
      slotMap = lastIndex bs0
      nslots = length bs0
      sc' = SN slotMap : sc
      steps = [ (slotMap Map.! bindName b, bindDomain b == Lazy, compile (withLabel cx b) sc' (bindingExpr b))
              | b <- bs ]
      bodyC = bodyK sc'
  in \env -> do
    slots <- newIOArray (0, max 0 (nslots - 1)) uninit
    let env' = FN slots env
    forM_ steps $ \(i, lazy, c) ->
      if lazy
        then do t <- newIORef (Pending (c env')); unsafeWriteIOArray slots i (VThunk t)
        else do v <- c env' >>= forceV; unsafeWriteIOArray slots i v
    bodyC env' slots   -- (a tail call: loops through blocks run in constant stack)

-- | A block's bindings, each after those of the block it uses (as the
-- compiled program has them: a binding may use one written after it), and
-- otherwise in the order written, so statements' effects keep theirs. (A
-- cycle, functions calling each other, keeps its order: closures read
-- their slots when called.)
dependencyOrder :: [Binding] -> [Binding]
dependencyOrder bs
  | not (any later ibs) = bs
  -- (two bindings of one name share its slot, the later one's: kept in order)
  | Set.size names /= length bs = bs
  | otherwise = map snd (reverse (snd (foldl' place (Set.empty, []) (map fst ibs))))
  where
    ibs = zip [0 :: Int ..] bs
    names = Set.fromList (map bindName bs)
    -- (a name's binding: the last of that name, as the block's slots are)
    pos = Map.fromList (zip (map bindName bs) [0 :: Int ..])
    uses b = [ j | n <- Set.toList (Set.intersection names (exprNames (bindingExpr b))), Just j <- [Map.lookup n pos] ]
    later (i, b) = any (> i) (uses b)
    -- (each binding's component: a cycle's bindings, or one alone)
    sccs = [ sort (flattenSCC c) | c <- stronglyConnComp [ (i, i, uses b) | (i, b) <- ibs ] ]
    compOf = IntMap.fromList [ (i, c) | c <- sccs, i <- c ]
    byIdx = IntMap.fromList ibs
    -- (a component placed after those it uses, its bindings in order)
    place st@(seen, _) i
      | i `Set.member` seen = st
      | otherwise =
          let c = compOf IntMap.! i
              ext = [ j | k <- c, j <- uses (byIdx IntMap.! k), j `notElem` c ]
              (seen', acc') = foldl' place (foldr Set.insert seen c, snd st) ext
          in (seen', reverse [ (k, byIdx IntMap.! k) | k <- c ] ++ acc')

-- | The names an expression uses and does not bind
exprNames :: Expr -> Set.Set Text
exprNames e = case e of
  Name n -> Set.singleton n
  BinOp _ l r -> Set.union (exprNames l) (exprNames r)
  App f x -> Set.union (exprNames f) (exprNames x)
  Lam p b -> Set.delete p (exprNames b)
  Record _ bs -> Set.unions (map (exprNames . bindingExpr) bs)
  FieldAccess x _ -> exprNames x
  Namespace bs -> block bs Set.empty
  Case x alts -> Set.union (exprNames x) (Set.unions
    [ Set.difference (Set.union (exprNames b) (maybe Set.empty exprNames g)) (Set.fromList (patVarsInOrder p))
    | Alt p g b <- alts ])
  Thunk x -> exprNames x
  ListLit xs -> Set.unions (map exprNames xs)
  With x bs -> block bs (exprNames x)
  Quote x -> exprNames x
  Splice x -> exprNames x
  _ -> Set.empty
  where
    block bs inner = Set.difference (Set.unions (inner : map (exprNames . bindingExpr) bs)) (Set.fromList (map bindName bs))

-- | A case alternative: match, then (guard and) body in a frame holding the
-- pattern's variables.
compileAlt :: Ctx -> Scope -> Alt -> (Env -> Value -> IO (Maybe (IO Value)))
compileAlt cx sc (Alt pat guard body) =
  let vars = patVarsInOrder pat
      slotMap = Map.fromList (zip vars [0 :: Int ..])
      hasVars = not (null vars)
      sc' = if hasVars then SN slotMap : sc else sc
      matcher = compilePat slotMap pat
      bodyC = compile cx sc' body
      guardC = fmap (compile cx sc') guard
      nvars = length vars
  in \env v -> do
    slots <- if hasVars then newIOArray (0, nvars - 1) uninit else pure noSlots
    ok <- matcher slots v
    if not ok then pure Nothing else do
      let env' = if hasVars then FN slots env else env
      case guardC of
        Nothing -> pure (Just (bodyC env'))
        Just g -> do
          gv <- g env'
          t <- truthy gv
          pure (if t then Just (bodyC env') else Nothing)

-- | (an empty frame for patterns without variables)
noSlots :: IOArray Int Value
noSlots = unsafeNoSlots
{-# NOINLINE noSlots #-}

unsafeNoSlots :: IOArray Int Value
unsafeNoSlots = unsafePerformIO (newIOArray (0, 0) uninit)
{-# NOINLINE unsafeNoSlots #-}

patVarsInOrder :: Pat -> [Text]
patVarsInOrder p = nub (go p)
  where
    go (PVar v) = [v]
    go (PRec _ fs) = concatMap (go . snd) fs
    go (PList ps rest) = concatMap go ps ++ maybe [] pure rest
    go _ = []

-- | Pattern matching (mi_match), binding variables into slots.
compilePat :: Map.Map Text Int -> Pat -> (IOArray Int Value -> Value -> IO Bool)
compilePat slots pat = case pat of
  PWild -> \_ _ -> pure True
  PVar v -> let i = slots Map.! v in \arr x -> unsafeWriteIOArray arr i x >> pure True
  PLit (IntLit n) -> \_ x -> do
    x' <- forceV x
    pure $ case x' of
      VInt m -> m == n
      VSized _ _ m -> m == n
      _ -> False
  PLit (FloatLit d) -> \_ x -> do
    x' <- forceV x
    pure $ case x' of
      VFloat m -> m == d
      VFloat32 f -> float2Double f == d
      _ -> False
  PLit (StringLit s) -> let b = TE.encodeUtf8 s in \_ x -> do
    x' <- forceV x
    pure $ case x' of
      VStr m -> m == b
      _ -> False
  PLit _ -> \_ _ -> pure False
  PList ps rest -> compilePat slots (listPat ps rest)
  PRec tag fps ->
    let subs = [(f, compilePat slots p) | (f, p) <- fps]
    in \arr x -> do
      x' <- forceV x
      case x' of
        VRec t fs | t == tag -> allFields arr fs subs
        -- (True matches 1 and False 0 too: comparisons give 1 or 0)
        VInt n | null fps, Just m <- lookup tag [("True", 1), ("False", 0)] -> pure (n == m)
        VSized _ _ n | null fps, Just m <- lookup tag [("True", 1), ("False", 0)] -> pure (n == m)
        _ -> pure False
  where
    listPat [] Nothing = PRec "Nil" []
    listPat [] (Just name) = PVar name
    listPat (p:ps) r = PRec "Cons" [("head", p), ("tail", listPat ps r)]
    allFields _ _ [] = pure True
    allFields arr fs ((f, m) : rest) =
      case fieldLookup f fs of
        Nothing -> pure False
        Just fv -> do
          ok <- m arr fv
          if ok then allFields arr fs rest else pure False

-- | A field by name, or by position for "_N" (mi_field / mi_match).
fieldLookup :: Text -> [(Text, Value)] -> Maybe Value
fieldLookup f fs
  | Just i <- positional f, i < length fs = Just (snd (fs !! i))
  | otherwise = lookup f fs
  where
    positional t = case T.uncons t of
      Just ('_', ds) | not (T.null ds), T.all (\c -> c >= '0' && c <= '9') ds -> Just (read (T.unpack ds))
      _ -> Nothing

fieldOf :: Text -> Value -> Text -> IO Value
fieldOf lbl v field = case v of
  VRec tag fs -> case fieldLookup field fs of
    Just fv -> pure fv
    Nothing -> throwIn lbl (T.concat ["field '", field, "' not found in record '", tag, "'"])
  _ -> throwIn lbl "field access on non-record"

-- | Function application.  A builtin's result is forced (as the runtime
-- forces what native functions return).
applyIn :: Text -> Value -> Value -> IO Value
applyIn lbl f x = case f of
  VFun _ g _ -> g x
  VQFun _ g -> g x
  VBuiltin _ g -> inFn lbl (g x)
  VCFun _ g -> inFn lbl (g x)
  VThunk _ -> forceV f >>= \f' -> applyIn lbl f' x
  _ -> throwIn lbl "apply on non-function"

-- | Apply a function value (for C callbacks).
applyValue :: Value -> Value -> IO Value
applyValue f x = forceV f >>= \f' -> applyIn "<callback>" f' x

-- | A builtin as a curried function value.
primValue :: Prim -> Value
primValue p = go (primArity p) []
  where
    go :: Int -> [Value] -> Value
    go n args
      | n <= 1 = VBuiltin (primName p) (\x -> primRun p (reverse (x : args)) >>= forceV)
      | otherwise = VBuiltin (primName p) (\x -> pure (go (n - 1) (x : args)))

-- ── The world ───────────────────────────────────────────────────────

ioFn :: Text -> (Value -> IO Value) -> Value
ioFn name f = VBuiltin name $ \v -> do
  inside <- insidePar
  when inside $
    failV (name <> ": effects are not allowed inside par (both halves must be pure)")
  f v

ioFn2 :: Text -> (Value -> Value -> IO Value) -> Value
ioFn2 name f = VBuiltin name (\x -> pure (ioFn name (f x)))

ioFn3 :: Text -> (Value -> Value -> Value -> IO Value) -> Value
ioFn3 name f = VBuiltin name (\x -> pure (ioFn2 name (f x)))

expectStr :: Text -> Value -> IO BS.ByteString
expectStr fn v0 = do
  v <- forceV v0
  case v of
    VStr s -> pure s
    _ -> failV (T.concat ["type error: ", fn, " expects a String, got ", typeName v])

-- | fs.read.stat (following a symbolic link) and fs.read.lstat
statFn :: Bool -> BS.ByteString -> Value -> IO Value
statFn follow name p = do
  path <- expectStr (TE.decodeUtf8 ("fs.read." <> name)) p
  r <- sysStat2 follow path
  pure $ case r of
    Left why -> mkErr ("Cannot " <> name <> ": " <> path <> ": " <> reasonBytes why)
    Right st -> mkOk (VRec ""
      [ ("size", VInt (fromIntegral (stSize st)))
      , ("isFile", flag (stKind st == 1))
      , ("isDir", flag (stKind st == 2))
      , ("mtime", VFloat (stMtime st))
      , ("isLink", flag (stLink st))
      , ("inode", int stInode), ("nlink", int stNlink), ("dev", int stDev), ("blocks", int stBlocks)
      , ("mode", int stMode), ("uid", int stUid), ("gid", int stGid) ])
      where int f = VInt (fromIntegral (f st))
  where flag b = VInt (if b then 1 else 0)

-- | Why a file could not be read, as the C runtime says it (strerror)
ioReason :: IOException -> IO String
ioReason e = case ioe_errno e of
  Just n -> sysReason (fromIntegral n)
  Nothing -> case ioe_type e of
    NoSuchThing -> errnoReason eNOENT
    PermissionDenied -> errnoReason eACCES
    InappropriateType -> errnoReason eISDIR
    _ -> pure (ioe_description e)

errnoReason :: Errno -> IO String
errnoReason (Errno n) = sysReason (fromIntegral n)

reasonBytes :: String -> BS.ByteString
reasonBytes = TE.encodeUtf8 . T.pack

pathOf :: BS.ByteString -> FilePath
pathOf = T.unpack . TE.decodeUtf8With TEE.lenientDecode

-- | A line in one write (lines from tasks running at once do not mix)
writeLine :: Handle -> Value -> IO ()
writeLine h v = do
  when (h == stderr) (hFlush stdout)
  s <- formatBytes v
  BS.hPut h (s <> "\n")

writeOut :: Handle -> Value -> IO ()
writeOut h v = do
  when (h == stderr) (hFlush stdout)
  s <- formatBytes v
  BS.hPut h s

-- | Tasks (world.task): each one's spawner, its own thread and its result,
-- by number
data TaskEntry = TaskEntry !ThreadId !ThreadId !(MVar (Either SomeException Value))

-- | What task.cancel raises in the task: it ends it (try does not catch it)
data TaskCancelled = TaskCancelled deriving Show
instance Exception TaskCancelled
taskTable :: IORef (Int, Map.Map Int TaskEntry)
taskTable = unsafePerformIO (newIORef (0, Map.empty))
{-# NOINLINE taskTable #-}

-- | spawn f: f world runs as a task of its own; the result is a Task
-- handle. An error in a task stops the program (it is raised in the task
-- that spawned it), as it does in compiled code.
spawnV :: Value -> Value -> IO Value
spawnV world f = do
  spawner <- myThreadId
  mv <- newEmptyMVar
  n <- atomicModifyIORef' taskTable (\(k, m) -> ((k + 1, m), k + 1))
  -- (masked but where it runs: a cancel that comes before the task has
  -- started is caught by the try, and none comes between the try and the
  -- putMVar; either would leave an await of it waiting forever)
  tid <- mask_ $ forkIOWithUnmask $ \unmask -> do
    r <- try (unmask (applyValue f world >>= forceV))
    putMVar mv r
    case r of
      Left e | Just TaskCancelled <- fromException e -> pure ()   -- (await says so)
             | otherwise -> throwTo spawner (asFatal e)
      Right _ -> pure ()
  atomicModifyIORef' taskTable (\(k, m) -> ((k, Map.insert n (TaskEntry spawner tid mv) m), ()))
  pure (VRec "Task" [("id", VInt (fromIntegral n))])

-- | cancel t: the task stops (an await of it is then an error); one that is
-- done already is left as it is. Only its spawner can cancel it.
cancelV :: Value -> IO Value
cancelV h0 = do
  n <- taskId "task.cancel" h0
  me <- myThreadId
  (_, m) <- readIORef taskTable
  case Map.lookup n m of
    Nothing -> failV "task.cancel: no such task (or it was already awaited)"
    Just (TaskEntry spawner tid mv)
      | spawner /= me -> failV "task.cancel: a task can only be cancelled by the task that spawned it"
      | otherwise -> do
          done <- not <$> isEmptyMVar mv
          unless done $ throwTo tid TaskCancelled
          pure (VInt 0)

taskId :: Text -> Value -> IO Int
taskId fn h0 = do
  h <- forceV h0
  case h of
    VRec "Task" [("id", i)] -> forceV i >>= \v -> case v of
      VInt k -> pure (fromIntegral k :: Int)
      _ -> failV ("type error: " <> fn <> " expects a Task")
    _ -> failV ("type error: " <> fn <> " expects a Task, got " <> typeName h)

-- | try f: f world, as Ok of its value, or Err of the message of an error
-- that stops it (where it would otherwise stop the program). Errors in par
-- halves and in tasks it spawns still stop the program.
tryV :: Value -> Value -> IO Value
tryV world f = do
  r <- try (applyValue f world >>= forceV)
  case r of
    Right v -> pure (mkOk v)
    Left e
      | Just (ErrorIn msg _) <- fromException e -> pure (mkErr (TE.encodeUtf8 msg))
      | Just (MiError msg) <- fromException e -> pure (mkErr (TE.encodeUtf8 msg))
      | otherwise -> throwIO e

-- | await t: the task's result, once it is done
awaitV :: Value -> IO Value
awaitV h0 = do
  n <- taskId "task.await" h0
  me <- myThreadId
  -- (a task is awaited once: its entry goes)
  found <- atomicModifyIORef' taskTable $ \(k, m) -> case Map.lookup n m of
    Just e@(TaskEntry spawner _ _) | spawner == me -> ((k, Map.delete n m), Right e)
    Just _ -> ((k, m), Left True)
    Nothing -> ((k, m), Left False)
  case found of
    Left False -> failV "task.await: no such task (or it was already awaited)"
    Left True -> failV "task.await: a task can only be awaited by the task that spawned it"
    Right (TaskEntry _ _ mv) -> readMVar mv >>= either awaitFailed pure
  where
    awaitFailed e
      | Just TaskCancelled <- fromException e = failV "task.await: the task was cancelled"
      | otherwise = throwIO e

-- | Channels (world.task.channel): its capacity (0: no limit), and a queue
-- of values and whether it is closed. (Values are shared, never copied:
-- none of them can change.)
data Chan = Chan !Int !(TVar (Seq.Seq Value, Bool))
chanTable :: IORef (Int, Map.Map Int Chan)
chanTable = unsafePerformIO (newIORef (0, Map.empty))
{-# NOINLINE chanTable #-}

chanNewV :: Value -> IO Value
chanNewV capV = do
  cap <- expectCount "task.channel" capV
  when (cap < 0) $ failV "task.channel: the capacity must be 0 (no limit) or more"
  tv <- newTVarIO (Seq.empty, False)
  let ch = Chan cap tv
  n <- atomicModifyIORef' chanTable (\(k, m) -> ((k + 1, Map.insert (k + 1) ch m), k + 1))
  pure (VRec "Channel" [("id", VInt (fromIntegral n))])

chanOf :: Text -> Value -> IO Chan
chanOf fn h0 = do
  h <- forceV h0
  n <- case h of
    VRec "Channel" [("id", i)] -> forceV i >>= \v -> case v of
      VInt k -> pure (fromIntegral k :: Int)
      _ -> failV ("type error: " <> fn <> " expects a Channel")
    _ -> failV ("type error: " <> fn <> " expects a Channel, got " <> typeName h)
  (_, m) <- readIORef chanTable
  maybe (failV (fn <> ": no such channel")) pure (Map.lookup n m)

chanSendV :: Value -> Value -> IO Value
chanSendV h v = do
  Chan cap tv <- chanOf "task.send" h
  ok <- atomically $ do
    (q, closed) <- readTVar tv
    if closed then pure False
    else if cap > 0 && Seq.length q >= cap then retry   -- (full: wait for room)
    else writeTVar tv (q Seq.|> v, closed) >> pure True
  if ok then pure (VInt 0) else failV "task.send: the channel is closed"

chanRecvV :: Value -> IO Value
chanRecvV h = do
  Chan _ tv <- chanOf "task.recv" h
  r <- atomically $ do
    (q, closed) <- readTVar tv
    case Seq.viewl q of
      x Seq.:< rest -> writeTVar tv (rest, closed) >> pure (Just x)
      Seq.EmptyL -> if closed then pure Nothing else retry
  pure (maybe mkNothing mkJust r)

-- | recv' ch secs: Just the next value, waiting up to secs seconds for one
-- (0 or less: not at all); Nothing if none came (or the channel is closed)
chanRecvTimeoutV :: Value -> Value -> IO Value
chanRecvTimeoutV h t = do
  Chan _ tv <- chanOf "task.recv'" h
  secs <- expectSeconds "task.recv'" t
  let take' = do
        (q, closed) <- readTVar tv
        case Seq.viewl q of
          x Seq.:< rest -> writeTVar tv (rest, closed) >> pure (Just x)
          Seq.EmptyL -> if closed then pure Nothing else retry
  r <- if secs <= 0
    then atomically (take' `orElse` pure Nothing)
    else maybe Nothing id <$> timeout (ceiling (secs * 1e6)) (atomically take')
  pure (maybe mkNothing mkJust r)

chanCloseV :: Value -> IO Value
chanCloseV h = do
  Chan _ tv <- chanOf "task.close" h
  atomically (modifyTVar' tv (\(q, _) -> (q, True)))
  pure (VInt 0)

buildWorld :: [String] -> Value
buildWorld argv = world
 where
 world = VRec "_world_"
  [ ("task", VRec "_task_"
      [ ("spawn", ioFn "task.spawn" (spawnV world))
      , ("await", ioFn "task.await" awaitV)
      , ("try", ioFn "task.try" (tryV world))
      , ("channel", ioFn "task.channel" chanNewV)
      , ("send", ioFn2 "task.send" chanSendV)
      , ("recv", ioFn "task.recv" chanRecvV)
      , ("recv'", ioFn2 "task.recv'" chanRecvTimeoutV)
      , ("cancel", ioFn "task.cancel" cancelV)
      , ("close", ioFn "task.close" chanCloseV)
      ])
  , ("argv", listToValue [VStr (TE.encodeUtf8 (T.pack a)) | a <- argv])
  , ("getEnv", ioFn "getEnv" $ \n -> do
        name <- expectStr "getEnv" n
        r <- lookupEnv (pathOf name)
        pure (maybe mkNothing (mkJust . VStr . TE.encodeUtf8 . T.pack) r))
  , ("io", VRec "_io_"
      [ ("println", ioFn "println" $ \v -> writeLine stdout v >> pure (VInt 0))
      , ("print", ioFn "print" $ \v -> writeOut stdout v >> pure (VInt 0))
      , ("readLine", ioFn "readLine" readLineV)
      , ("eprintln", ioFn "eprintln" $ \v -> writeLine stderr v >> pure (VInt 0))
      , ("eprint", ioFn "eprint" $ \v -> writeOut stderr v >> pure (VInt 0))
      , ("readAll", ioFn "readAll" $ \_ -> hFlush stdout >> VStr <$> BS.hGetContents stdin)
      ])
  , ("fs", VRec "_fs_"
      [ ("read", VRec "_fs_read_"
          [ ("file", ioFn "fs.read.file" $ \p -> do
                path <- expectStr "fs.read.file" p
                -- (a folder opens on some systems, and reads as nothing)
                isDir <- doesDirectoryExist (pathOf path)
                r <- if isDir then pure (Left (errnoReason eISDIR)) else
                       either (Left . ioReason) Right <$> try (BS.readFile (pathOf path))
                case r of
                  Right s -> pure (mkOk (VStr s))
                  Left why -> why >>= \w -> pure (mkErr ("Cannot open file: " <> path <> ": " <> reasonBytes w)))
          , ("exists", ioFn "fs.read.exists" $ \p -> do
                path <- expectStr "fs.read.exists" p
                e <- doesPathExist (pathOf path)
                pure (VInt (if e then 1 else 0)))
          , ("list", ioFn "fs.read.list" $ \p -> do
                path <- expectStr "fs.read.list" p
                r <- sysListDir path
                pure $ case r of
                  Right names -> mkOk (listToValue (map VStr names))
                  Left why -> mkErr ("Cannot list directory: " <> path <> ": " <> reasonBytes why))
          , ("stat", ioFn "fs.read.stat" (statFn True "stat"))
          , ("link", ioFn "fs.read.link" $ \p -> do
                path <- expectStr "fs.read.link" p
                r <- sysReadLink path
                pure $ case r of
                  Just target -> mkOk (VStr target)
                  Nothing -> mkErr ("Not a symbolic link: " <> path))
          , ("lstat", ioFn "fs.read.lstat" (statFn False "lstat"))
          ])
      , ("write", VRec "_fs_write_"
          [ ("file", ioFn2 "fs.write.file" $ writeFileV "fs.write.file" "write" BS.writeFile)
          , ("append", ioFn2 "fs.write.append" $ writeFileV "fs.write.append" "append to" BS.appendFile)
          , ("remove", ioFn "fs.write.remove" $ \p -> do
                path <- expectStr "fs.write.remove" p
                let fp = pathOf path
                isDir <- doesDirectoryExist fp
                r <- try (if isDir then removeDirectory fp else removeFile fp)
                pure $ case r of
                  Right () -> mkOk (VInt 0)
                  Left (_ :: IOException) -> mkErr ("Cannot remove: " <> path))
          , ("mkdir", ioFn "fs.write.mkdir" $ \p -> do
                path <- expectStr "fs.write.mkdir" p
                ok <- sysMkdirs path
                pure (if ok then mkOk (VInt 0) else mkErr ("Cannot create directory: " <> path)))
          ])
      ])
  , ("time", VRec "_time_"
      [ ("now", ioFn "time.now" $ \_ -> VFloat <$> sysTimeNow)
      , ("monotonic", ioFn "time.monotonic" $ \_ -> VFloat <$> sysTimeMonotonic)
      , ("sleep", ioFn "time.sleep" $ \v -> do
            secs <- expectSeconds "time.sleep" v
            hFlush stdout
            -- (a delay rather than the C call: other tasks keep running)
            when (secs > 0) $ threadDelay (round (secs * 1e6))
            pure (VInt 0))
      ])
  , ("random", VRec "_random_"
      [ ("bytes", ioFn "random.bytes" $ \v -> do
            n <- expectCount "random.bytes" v
            r <- sysRandomBytes (max 0 n)
            maybe (failV "random.bytes: no OS entropy source") (pure . VStr) r)
      , ("seed", ioFn "random.seed" $ \_ -> do
            r <- sysRandomBytes 8
            case r of
              Nothing -> failV "random.seed: no OS entropy source"
              Just b -> pure (VInt (BS.foldl' (\acc w -> acc * 256 + fromIntegral w) 0 b
                                     `mod` (2 ^ (63 :: Int)))))
      ])
  , ("process", VRec "_process_"
      [ ("exec", ioFn2 "process.exec" execV)
      , ("run", ioFn "process.run" runV)
      , ("spawn", ioFn "process.spawn" spawnProcV)
      , ("write", ioFn2 "process.write" procWriteV)
      , ("readLine", ioFn "process.readLine" (procReadV "process.readLine" True (pure 0)))
      , ("read", ioFn2 "process.read" (\h n -> procReadV "process.read" False (expectCount "process.read" n) h))
      , ("closeInput", ioFn "process.closeInput" procCloseInputV)
      , ("put", ioFn3 "process.put" procPutV)
      , ("get", ioFn3 "process.get" procGetV)
      , ("wait", ioFn "process.wait" procWaitV)
      , ("kill", ioFn "process.kill" procKillV)
      , ("exit", ioFn "process.exit" $ \c -> do
            v <- forceV c
            code <- case v of
              VInt n -> pure n
              VSized _ _ n -> pure n
              _ -> failV ("type error: process.exit expects an Int index, got " <> typeName v)
            hFlush stdout
            exitWithCode code)
      ])
  ]
  where
    writeFileV fn what op p c = do
      path <- expectStr fn p
      contents <- expectStr fn c
      r <- try (op (pathOf path) contents)
      pure $ case r of
        Right () -> mkOk (VInt 0)
        Left (_ :: IOException) -> mkErr (BS.concat ["Cannot ", what, " file: ", path])

expectSeconds :: Text -> Value -> IO Double
expectSeconds fn v0 = do
  v <- forceV v0
  case v of
    VFloat d -> pure d
    VFloat32 f -> pure (realToFrac f)
    VInt n -> pure (fromIntegral n)
    VSized _ _ n -> pure (fromIntegral n)
    _ -> failV (T.concat ["type error: ", fn, " expects a number of seconds, got ", typeName v])

expectCount :: Text -> Value -> IO Int
expectCount fn v0 = do
  v <- forceV v0
  case v of
    VInt n -> pure (fromIntegral n)
    VSized _ _ n -> pure (fromIntegral n)
    _ -> failV (T.concat ["type error: ", fn, " expects an Int, got ", typeName v])

readLineV :: Value -> IO Value
readLineV p = do
  prompt <- forceV p
  case prompt of
    VStr s | not (BS.null s) -> BS.hPut stdout s
    _ -> pure ()
  hFlush stdout
  eof <- hIsEOF stdin
  if eof then pure mkNothing else do
    line <- BS.hGetLine stdin
    let line' = if not (BS.null line) && BC.last line == '\r' then BS.init line else line
    pure (mkJust (VStr line'))

-- | exec: the command through the shell, each argument quoted literally.
execV :: Value -> Value -> IO Value
execV c a = do
  cmd <- expectStr "process.exec" c
  args <- listItems a
  argBytes <- mapM (expectStr "process.exec") args
  let cmdline = BS.concat (cmd : map quoteArg argBytes)
  hFlush stdout
  r <- try (readCreateProcessWithExitCode (shell (pathOf cmdline)) "")
  case r of
    Left (_ :: IOException) -> pure (mkErr "Failed to execute command")
    Right (ExitSuccess, out, _) -> pure (mkOk (VStr (TE.encodeUtf8 (T.pack out))))
    Right (ExitFailure n, _, _) -> pure (mkErr (BC.pack ("Command exited with status " ++ show n)))
  where
    isWin = take 5 System.Info.os == "mingw"
    quoteArg s
      | isWin = BS.concat [" \"", BS.intercalate "\\\"" (BC.split '"' s), "\""]
      | otherwise = BS.concat [" '", BS.intercalate "'\\''" (BC.split '\'' s), "'"]
    listItems v0 = do
      v <- forceV v0
      case v of
        VRec "Cons" ((_, h) : (_, t) : _) -> (h :) <$> listItems t
        _ -> pure []

-- | run (cmd = ...; args = [...]; stdin = ...; cwd = ...; env = ["K=v"]):
-- the program run directly, no shell (runtime/milang_sys.c does the work
-- for both backends).
runV :: Value -> IO Value
runV spec0 = do
  spec <- forceV spec0
  fields <- case spec of
    VRec _ fs -> pure fs
    _ -> failV ("type error: process.run expects a record (cmd = ...; args = [...]), got " <> typeName spec)
  let field n = traverse forceV (lookup n fields)
      str what v = expectStr ("process.run " <> what) v
      strs what v = listItems v >>= mapM (str what)
  cmd <- field "cmd" >>= maybe (failV "process.run: the record needs a cmd field") (str "cmd")
  args <- field "args" >>= maybe (pure []) (strs "args")
  input <- field "stdin" >>= maybe (pure BS.empty) (str "stdin")
  cwd <- field "cwd" >>= traverse (str "cwd")
  env <- field "env" >>= traverse (strs "env")
  forM_ (concat env) $ \e -> unless (BC.elem '=' e) $
    failV ("process.run: env entries are \"NAME=value\", got \"" <> TE.decodeUtf8With TEE.lenientDecode e <> "\"")
  hFlush stdout
  r <- sysRun (cmd : args) cwd env input
  pure $ case r of
    Left msg -> mkErr (BC.pack msg <> ": " <> cmd)
    Right (status, out, err) -> mkOk (VRec ""
      [ ("status", VInt (fromIntegral status)), ("stdout", VStr out), ("stderr", VStr err) ])
  where
    listItems v0 = do
      v <- forceV v0
      case v of
        VRec "Cons" ((_, h) : (_, t) : _) -> (h :) <$> listItems t
        _ -> pure []

-- | spawn (cmd = ...; args = [...]; cwd = ...; env = ["K=v"]): a program
-- that keeps running, its input and output piped to us (its errors go to
-- ours). Ok (Process (id; pid)), or Err why it could not start.
spawnProcV :: Value -> IO Value
spawnProcV spec0 = do
  spec <- forceV spec0
  fields <- case spec of
    VRec _ fs -> pure fs
    _ -> failV ("type error: process.spawn expects a record (cmd = ...; args = [...]), got " <> typeName spec)
  let field n = traverse forceV (lookup n fields)
      str what v = expectStr ("process.spawn " <> what) v
      strs what v = listItems v >>= mapM (str what)
  cmd <- field "cmd" >>= maybe (failV "process.spawn: the record needs a cmd field") (str "cmd")
  args <- field "args" >>= maybe (pure []) (strs "args")
  cwd <- field "cwd" >>= traverse (str "cwd")
  env <- field "env" >>= traverse (strs "env")
  forM_ (concat env) $ \e -> unless (BC.elem '=' e) $
    failV ("process.spawn: env entries are \"NAME=value\", got \"" <> TE.decodeUtf8With TEE.lenientDecode e <> "\"")
  shared <- field "shared" >>= maybe (pure 0) (\v -> expectCount "process.spawn shared" v)
  when (shared < 0) $ failV ("process.spawn: shared is a number of bytes (0 or more), got " <> T.pack (show shared))
  hFlush stdout
  r <- sysSpawn (cmd : args) cwd env shared
  pure $ case r of
    Left msg -> mkErr (BC.pack msg <> ": " <> cmd)
    Right (i, pid) -> mkOk (VRec "Process" [("id", VInt (fromIntegral i)), ("pid", VInt (fromIntegral pid))])
  where
    listItems v0 = do
      v <- forceV v0
      case v of
        VRec "Cons" ((_, h) : (_, t) : _) -> (h :) <$> listItems t
        _ -> pure []

-- | A Process, or (process = p; timeout = seconds): its id and the timeout
-- (negative: none)
procOf :: Text -> Value -> IO (Int, Double)
procOf fn v0 = do
  v <- forceV v0
  case v of
    VRec "Process" fs | Just i <- lookup "id" fs -> (\n -> (n, -1)) <$> idOf i
    VRec _ fs | Just p <- lookup "process" fs -> do
      (n, _) <- procOf fn p
      t <- maybe (pure (-1)) (expectSeconds fn) (lookup "timeout" fs)
      pure (n, max 0 t)
    _ -> failV (T.concat ["type error: ", fn, " expects a Process (or (process = p; timeout = seconds)), got ", typeName v])
  where
    idOf i = forceV i >>= \x -> case x of
      VInt n -> pure (fromIntegral n)
      _ -> failV (fn <> ": not a Process")

noProc :: Text -> IO a
noProc fn = failV (fn <> ": no such process")

-- (The interpreter runs tasks as green threads in one OS thread, so it
-- never blocks in C waiting on a program: it asks with no wait, and waits
-- here between asks, letting the other tasks run.)
pollWait :: Double -> Int -> IO Bool
pollWait deadline tries = do
  now <- sysTimeMonotonic
  if deadline >= 0 && now >= deadline then pure False else do
    threadDelay (min 10000 (500 * (tries + 1)))
    pure True

deadlineOf :: Double -> IO Double
deadlineOf t = if t < 0 then pure (-1) else (+ t) <$> sysTimeMonotonic

procWriteV :: Value -> Value -> IO Value
procWriteV h s = do
  (i, _) <- procOf "process.write" h
  bytes <- expectStr "process.write" s
  let go b tries = do
        r <- sysProcWrite i b 0
        case r of
          Left "no such process" -> noProc "process.write"
          Left msg -> pure (mkErr (BC.pack msg))
          Right Nothing -> pure (mkOk (VInt 0))
          Right (Just n) -> do
            _ <- pollWait (-1) (if n > 0 then 0 else tries)
            go (BS.drop n b) (if n > 0 then 0 else tries + 1)
  go bytes 0

-- | readLine p / read p n: Just what it wrote, Nothing at the end of its
-- output, Timeout when a timeout was given and passed
procReadV :: Text -> Bool -> IO Int -> Value -> IO Value
procReadV fn line count h = do
  (i, t) <- procOf fn h
  n <- count
  deadline <- deadlineOf t
  let go tries = do
        r <- sysProcRead i line n 0
        case r of
          SysGot bytes -> pure (mkJust (VStr bytes))
          SysEnd -> pure mkNothing
          SysNoProc -> noProc fn
          SysTimeout -> do
            more <- pollWait deadline tries
            if more then go (tries + 1) else pure (VRec "Timeout" [])
  go (0 :: Int)

-- | put p offset bytes / get p offset n: the memory shared with a program
-- (spawn's shared), written or read at a byte offset
procRegion :: Text -> Value -> Int -> Int -> IO (Either Value (Ptr Word8))
procRegion fn h off n = do
  (i, _) <- procOf fn h
  r <- sysProcShared i
  case r of
    Left () -> noProc fn
    Right Nothing -> pure (Left (mkErr "it was started without shared memory"))
    Right (Just (p, size))
      | off < 0 || n < 0 || off + n > size -> pure (Left (mkErr "out of the shared memory's range"))
      | otherwise -> pure (Right (p `plusPtr` off))

procPutV :: Value -> Value -> Value -> IO Value
procPutV h o b = do
  off <- expectCount "process.put" o
  bytes <- expectStr "process.put" b
  r <- procRegion "process.put" h off (BS.length bytes)
  case r of
    Left e -> pure e
    Right p -> do
      BSU.unsafeUseAsCStringLen bytes $ \(src, n) -> copyBytes p (castPtr src) n
      pure (mkOk (VInt 0))

procGetV :: Value -> Value -> Value -> IO Value
procGetV h o c = do
  off <- expectCount "process.get" o
  n <- expectCount "process.get" c
  r <- procRegion "process.get" h off n
  case r of
    Left e -> pure e
    Right p -> mkOk . VStr <$> BS.packCStringLen (castPtr p, n)

procCloseInputV :: Value -> IO Value
procCloseInputV h = do
  (i, _) <- procOf "process.closeInput" h
  ok <- sysProcCloseInput i
  if ok then pure (VInt 0) else noProc "process.closeInput"

-- | wait p: its input closed, its exit status once it exits (Timeout when a
-- timeout was given and passed)
procWaitV :: Value -> IO Value
procWaitV h = do
  (i, t) <- procOf "process.wait" h
  hFlush stdout
  deadline <- deadlineOf t
  let go tries = do
        r <- sysProcWait i 0
        case r of
          Just (Just status) -> pure (VInt (fromIntegral status))
          Nothing -> noProc "process.wait"
          Just Nothing -> do
            more <- pollWait deadline tries
            if more then go (tries + 1) else pure (VRec "Timeout" [])
  go (0 :: Int)

procKillV :: Value -> IO Value
procKillV h = do
  (i, _) <- procOf "process.kill" h
  ok <- sysProcKill i
  if ok then pure (VInt 0) else noProc "process.kill"

-- | The process status for an integer (C's (int) conversion).
exitCodeOf :: Integer -> Int
exitCodeOf n = let low = n `mod` 4294967296
               in fromInteger (if low >= 2147483648 then low - 4294967296 else low)

exitWithCode :: Integer -> IO a
exitWithCode n = let c = exitCodeOf n in if c == 0 then exitSuccess else exitWith (ExitFailure c)

-- ── Running a program ───────────────────────────────────────────────

-- | Run a reduced program: call main with the world, or (script mode)
-- print every top-level binding except the hidden ones.
runInterpreted :: FFIHooks -> Set.Set Text -> [String] -> Expr -> IO ExitCode
runInterpreted ffi hidden argv prog = do
  hSetBinaryMode stdout True
  hSetBinaryMode stdin True
  hSetBuffering stdout (BlockBuffering Nothing)
  cache <- newIORef Map.empty
  let world = buildWorld argv
      prims' = Map.fromList [(primName p, primValue p) | p <- prims]
      noGc = VBuiltin "gc_manage" (\_ -> pure (VBuiltin "gc_manage" (\_ -> failV "gc_manage: the C FFI is not available")))
      globals0 = Map.insert "runtime" (VBuiltin "runtime" pure)
                   (Map.insert "gc_manage" (maybe noGc id (ffiGcManage ffi)) prims')
  result <- try $ case prog of
    Namespace bs -> do
      let rbs = runtimeBindings bs
          hasMain = any isMainBinding rbs
          globals = if hasMain then globals0 else Map.insert "world" world globals0
          cx = Ctx "<top level>" globals ffi cache
          slotOf = lastIndex rbs
          code = compileBlock cx [] rbs $ \_ -> \_ slots -> do
            if hasMain
              then do
                mainV <- unsafeReadIOArray slots (slotOf Map.! "main")
                applyIn "main" mainV world >>= forceV
              else do
                forM_ rbs $ \b -> unless (Set.member (bindName b) hidden) $ do
                  v <- unsafeReadIOArray slots (slotOf Map.! bindName b)
                  s <- formatBytes v
                  BS.hPut stdout (BS.concat [TE.encodeUtf8 (bindName b), " = ", s, "\n"])
                pure (VInt 0)
      code Top
    e -> do
      let cx = Ctx "<top level>" (Map.insert "world" world globals0) ffi cache
      v <- compile cx [] e Top
      s <- formatBytes v
      BS.hPut stdout (s <> "\n")
      pure (VInt 0)
  hFlush stdout
  case result of
    Right v -> ffiFinish ffi >> hFlush stdout >> pure (case v of
      VInt n -> code n
      VSized _ _ n -> code n
      _ -> ExitSuccess)
    Left ex
      | Just (_ :: ExitCode) <- fromException ex -> do   -- process.exit
          ffiFinish ffi
          hFlush stdout
          throwIO ex
      | otherwise -> do
          hFlush stdout
          reportError ex
          pure (ExitFailure 1)
  where
    code n = let c = exitCodeOf n in if c == 0 then ExitSuccess else ExitFailure c

-- | Run a program's main with the world, as runInterpreted does, and give
-- back what main returned (forced), or what it failed with. For the REPL:
-- output is flushed, and an exit (world.process.exit) is passed on.
runMainValue :: FFIHooks -> [String] -> Expr -> IO (Either SomeException Value)
runMainValue ffi argv prog = do
  cache <- newIORef Map.empty
  let world = buildWorld argv
      prims' = Map.fromList [(primName p, primValue p) | p <- prims]
      noGc = VBuiltin "gc_manage" (\_ -> pure (VBuiltin "gc_manage" (\_ -> failV "gc_manage: the C FFI is not available")))
      globals = Map.insert "runtime" (VBuiltin "runtime" pure)
                  (Map.insert "gc_manage" (maybe noGc id (ffiGcManage ffi)) prims')
  result <- try $ case prog of
    Namespace bs -> do
      let rbs = runtimeBindings bs
          cx = Ctx "<top level>" globals ffi cache
          slotOf = lastIndex rbs
          code = compileBlock cx [] rbs $ \_ -> \_ slots -> case Map.lookup "main" slotOf of
            Just i -> do
              mainV <- unsafeReadIOArray slots i
              applyIn "main" mainV world >>= deepForce
            Nothing -> failV "the REPL's program has no main"
      code Top
    _ -> failV "the REPL's program is not a block"
  hFlush stdout
  case result of
    Left ex | Just (_ :: ExitCode) <- fromException ex -> ffiFinish ffi >> throwIO ex
    _ -> pure result

-- | A value as the REPL shows it: as toString writes it, but with strings
-- quoted (so "1" and 1 differ), in lists and records too
showValue :: Value -> IO Text
showValue v0 = do
  v <- forceV v0
  case v of
    VStr b -> pure (T.pack (show (TE.decodeUtf8With (\_ _ -> Just '\xFFFD') b)))
    VRec tag fs -> do
      items <- listItems v
      case items of
        Just xs -> (\ss -> "[" <> T.intercalate ", " ss <> "]") <$> mapM showValue xs
        Nothing
          | not (T.null tag) && null fs -> pure tag
          | otherwise -> do
              let tuple = and [n == T.pack ('_' : show i) | (i, (n, _)) <- zip [0 :: Int ..] fs]
              parts <- mapM (\(n, fv) -> (\t -> if tuple then t else n <> " = " <> t) <$> showValue fv) fs
              let open = if T.null tag then "(" else tag <> " ("
                  close = if tuple && length fs == 1 then ",)" else ")"
              pure (open <> T.intercalate (if tuple then ", " else "; ") parts <> close)
    _ -> TE.decodeUtf8With (\_ _ -> Just '\xFFFD') <$> formatValue v
  where
    -- (a proper list: Cons cells ending in Nil)
    listItems v = case v of
      VRec "Nil" [] -> pure (Just [])
      VRec "Cons" [("head", h), ("tail", t)] -> do
        t' <- forceV t
        fmap (h :) <$> listItems t'
      _ -> pure Nothing

isMainBinding :: Binding -> Bool
isMainBinding b = bindName b == "main" && (not (null (bindParams b)) || isLam (bindBody b))
  where isLam (Lam _ _) = True
        isLam _ = False

reportError :: SomeException -> IO ()
reportError ex
  | Just (Fatal e) <- fromException ex = reportError e
  | Just (ErrorIn msg lbl) <- fromException ex = do
      BS.hPut stderr (TE.encodeUtf8 msg <> "\n")
      unless (lbl == "<top level>") $ BS.hPut stderr (TE.encodeUtf8 ("  in " <> lbl) <> "\n")
  | Just (MiError msg) <- fromException ex = BS.hPut stderr (TE.encodeUtf8 msg <> "\n")
  | Just StackOverflow <- fromException ex =
      hPutStrLn stderr "error: stack overflow (most likely deep non-tail recursion)"
  | Just (ec :: ExitCode) <- fromException ex = throwIO ec
  | otherwise = hPutStrLn stderr ("error: " ++ show ex)

-- ── Compile-time evaluation ─────────────────────────────────────────

-- | The threads running a compile-time evaluation (see evalClosed)
{-# NOINLINE budgetedThreads #-}
budgetedThreads :: IORef (Set.Set ThreadId)
budgetedThreads = unsafePerformIO (newIORef Set.empty)

-- | Evaluate a closed expression for the reducer: no world, no C
-- functions. The result is forced completely (record fields, list cells).
-- Nothing when evaluation fails or allocates more than the budget (bytes),
-- which also stops deep or endless recursion. Allocation, unlike time,
-- is the same on every run, so compilation stays deterministic. Also
-- returns the bytes allocated, and whether it stopped for lack of budget
-- (or stack) rather than an error in the program.
-- (the result; the allocation used; whether the budget ran out; and the
-- program's error, an error call's message, when it failed with one; and
-- what stopped it, whatever it was, when it failed)
evalClosed :: Int64 -> (Maybe Value -> Value -> IO (Maybe Value)) -> Expr -> IO (Maybe Value, Int64, Bool, Maybe Text, Text)
evalClosed budget reflectV e = do
  cache <- newIORef Map.empty
  let prims' = Map.fromList [(primName p, primValue p) | p <- prims]
      noGc = VBuiltin "gc_manage" (\_ -> pure (VBuiltin "gc_manage" (\_ -> failV "gc_manage is not available at compile time")))
      -- (reflect, by the reducer: a function's code, from the code it was
      -- made from)
      reflectB = VBuiltin "reflect" (\f -> forceV f >>= reflectV Nothing >>= maybe (failV "reflect needs a function known at compile time (a function defined by name, as at the top level, not a value computed at run time)") pure)
      reflectWithB = VBuiltin "reflectWith" (\o -> pure (VBuiltin "reflectWith" (\f -> do
        o' <- forceV o
        forceV f >>= reflectV (Just o') >>= maybe (failV "reflectWith needs a function known at compile time, and its options (a function defined by name, as at the top level, not a value computed at run time)") pure)))
      -- (runtime x: known only when the program runs, so not here: a value
      -- that fails if it is used. It can be bound and passed on, as a
      -- library binds a function marked runtime (a gpu builtin) that code
      -- it makes calls by name: made into code (Core.Reduce's
      -- valueToCode), a capture of it is its name.)
      runtimeB = VBuiltin "runtime" (\_ -> pure runtimeStub)
      runtimeStub = VBuiltin "runtime" (\_ -> failV "runtime: a value known only when the program runs")
      cx = Ctx "<compile time>" (Map.insert "runtime" runtimeB (Map.insert "reflect" reflectB (Map.insert "reflectWith" reflectWithB (Map.insert "gc_manage" noGc prims')))) noFFI cache
  writeIORef lastErrorCall Nothing
  -- (an evaluation within another, as reflect's reduction can run: within
  -- what the outer one has left, and the outer one, its allocation counted,
  -- limited again after it)
  tid <- myThreadId
  outer <- Set.member tid <$> readIORef budgetedThreads
  outerLeft <- getAllocationCounter
  let budget' = if outer then max 0 (min budget outerLeft) else budget
  atomicModifyIORef' budgetedThreads (\s -> (Set.insert tid s, ()))
  r <- try (do
         setAllocationCounter budget'
         enableAllocationLimit
         v <- compile cx [] e Top >>= deepForce
         disableAllocationLimit
         pure v)
  disableAllocationLimit
  left <- getAllocationCounter
  called <- readIORef lastErrorCall
  let used = max 0 (min budget' (budget' - left))
  if outer
    then setAllocationCounter (outerLeft - used) >> enableAllocationLimit
    else atomicModifyIORef' budgetedThreads (\s -> (Set.delete tid s, ()))
  pure (case r of
    Right v -> (Just v, used, False, Nothing, "")
    Left (ex :: SomeException) -> (Nothing, used, exhausted ex, programError called ex, stopped ex))
  where
    -- (only an error call's: not what the evaluator could not do, a name
    -- it was not given)
    programError called ex
      | Just (ErrorIn msg lbl) <- fromException ex, called == Just msg =
          Just (if lbl `elem` ["<top level>", "<compile time>"] then msg else msg <> " (in " <> lbl <> ")")
      | Just (MiError msg) <- fromException ex, called == Just msg = Just msg
      | otherwise = Nothing
    stopped ex = case fromException ex of
      Just (ErrorIn msg _) -> msg
      _ | Just (MiError msg) <- fromException ex -> msg
        | otherwise -> T.pack (takeWhile (/= '\n') (show ex))
    exhausted ex = case fromException ex of
      Just AllocationLimitExceeded -> True
      Nothing -> case fromException ex of
        Just StackOverflow -> True
        Just HeapOverflow -> True
        _ -> False

-- | A value with its record fields (and list cells) forced
deepForce :: Value -> IO Value
deepForce v0 = do
  v <- forceV v0
  case v of
    VRec t fs -> VRec t <$> mapM (\(n, x) -> (,) n <$> deepForce x) fs
    _ -> pure v
