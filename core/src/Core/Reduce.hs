{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
module Core.Reduce
  ( reduce, reduceProgram, reduceWithEnv, Env, emptyEnv, builtinEnv
  , Warning(..), warnings, takeEvalFailures, takeEvalOverBudget
  , stripRuntime, ExplainEvent(..), setExplain, takeExplain, sourceNameOf, initOrder, orderProgram
  , exprFreeVars, patVars, exprSize, isIfCase, isPrivateName, chainOpen, primOperatorsToBinOps
  , envInsert, envMap, envLookup
  , substExpr
  , nativeBuiltinNames
  , builtinNames
  , worldCapabilities, Target(..), Threads(..), targetWorld, builtinEnvFor
  , markReduced, valueToExpr
  , ReduceLog(..), Short(..), captureReduceLog, replayReduceLog
  , ImportHook, setImportHook
  ) where

import Core.Capabilities (CapContext(..), CapIssue(..), capabilityIssues)
import Core.Builtins (runtimeBuiltinNames)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Graph (stronglyConnComp, SCC(..))
import Data.List (isPrefixOf, foldl', nub, nubBy, partition)
import Text.Read (readMaybe)
import Data.Maybe (isJust, isNothing, fromMaybe)
import Data.Char (isAlpha, isDigit, isUpper, ord)
import Data.Text.Encoding (encodeUtf8, decodeUtf8')
import qualified Data.ByteString as BS
import Data.Bits (xor)


import Core.Syntax
import Core.Value (Value(..), FunSrc(..), Thunk(..), FoldStop(..), runFold, wrapSized, listToValue)
import Core.Prim (Prim(..), lookupPrim, prims, binop, binopNames)
import Core.Prelude (ffiNamespace, preludeBindings)
import Core.Eval (evalClosed)
import Data.IORef (IORef, newIORef, readIORef, atomicModifyIORef', writeIORef)
import Data.Int (Int64)
import Control.Monad (unless, when)
import Control.Exception (evaluate)
import System.CPUTime (getCPUTime)
import Data.Word (Word8)
import System.IO.Unsafe (unsafePerformIO)
import System.Mem.StableName (StableName, makeStableName, hashStableName, eqStableName)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Sequence as Seq
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import GHC.Generics (Generic)

-- ── Environment ───────────────────────────────────────────────────

data Env = Env
  { envMap    :: !(Map.Map Text Expr)
  , envRec    :: !(Set.Set Text)      -- recursive (cyclic) names
  , envImpure :: !(Set.Set Text)      -- world-tainted names
  , envLetBound :: !(Set.Set Text)    -- names from With bindings (have runtime let-binding)
  , envTypes  :: !(Map.Map Text Expr) -- type annotations (:: domain)
  , envTraits :: !(Map.Map Text Expr) -- trait annotations (:~ domain)
  , envWarns  :: ![Warning]           -- accumulated warnings/errors
  , envRecUnrolls :: !(Map.Map Text Int)  -- per-function recursive unroll count
  , envRecArgs :: !(Map.Map Text [[Expr]]) -- the arguments of each unrolling
                                        -- of a recursive function in this
                                        -- chain (see growing)
  , envInlined :: !Bool                 -- reducing an inlined copy of a function
                                        -- body (checked where it is defined)
  , envSpine :: Maybe Text              -- the function being unrolled over a
                                        -- list of known length, if any
  , envFVCache :: Set.Set Text          -- free vars of values ever inserted (a
                                        -- superset of those of envMap's values;
                                        -- lazy, for capture checks)
  , envScope :: Set.Set Text            -- names bound by an enclosing lambda or
                                        -- pattern (unbound in envMap, but
                                        -- bound): for compiles
  , envWorld :: [[Text]]                -- the world's capabilities on the
                                        -- target compiled for (compiles)
  , envTried :: !Bool                   -- reducing what world.task.try runs:
                                        -- its errors are caught, so one met
                                        -- at compile time is not warned of
  , envOwner :: !Text                  -- the binding being reduced (of
                                        -- a block, a module's or the
                                        -- program's): what compile-time
                                        -- evaluation spends is its
  , envLater :: ![ArgKind]              -- reducing the function of a call
                                        -- given more arguments after (f a b
                                        -- c: f a, b and c): what they are,
                                        -- for whether to inline f (see
                                        -- keepCall)
  , envReflect :: !Bool                 -- reducing a function for reflect:
                                        -- every helper it calls is inlined,
                                        -- whatever its size
  , envKeep :: !KeepFns                -- reducing for reflectWith: the
                                        -- helpers whose calls stay calls
                                        -- (their code in defs)
  , envPreReduced :: !(Set.Set Text)   -- functions hoisted out of a module
                                        -- reduced when it was loaded (see
                                        -- hoistModules): kept as they are
  , envDone :: !(Map.Map Text (Int, Maybe Expr))
                                        -- a block's value bindings as
                                        -- evalBindings reduced them, in the
                                        -- order it did (Nothing: not to be
                                        -- kept as it is):
                                        -- evalBindings reduced them: the
                                        -- block keeps these, not reducing
                                        -- each again (and so every block in
                                        -- it, twice at each level)
  } deriving (Show)

-- | Which named helpers a reflection keeps as calls, rather than inlining
-- them: none (reflect), all of them (reflectWith's first look, to count
-- them), or those its policy chose
data KeepFns = KeepNone | KeepAll | KeepOnly !(Set.Set Text)
  deriving (Show)

data Warning
  = TypeWarning (Maybe SrcPos) Text Text  -- pos, name, message
  | TraitWarning (Maybe SrcPos) Text Text
  | GeneralWarning (Maybe SrcPos) Text
  deriving (Show)

emptyEnv :: Env
emptyEnv = Env Map.empty Set.empty Set.empty Set.empty Map.empty Map.empty [] Map.empty Map.empty False Nothing Set.empty Set.empty
               (map fst worldCapabilities) False "" [] False KeepNone Set.empty Map.empty

-- | Initial env with Builtin entries for all builtin names.
-- When the prelude is evaluated, its definitions override these entries.
-- Prelude bodies that reference builtins before they're overridden get
-- unshadowable Builtin nodes baked in.
builtinEnv :: Env
builtinEnv = builtinEnvFor Native

-- | The initial env for compiling for a target (its world's capabilities)
builtinEnvFor :: Target -> Env
builtinEnvFor t = foldl (\e n -> envInsert n (Builtin n) e) emptyEnv { envWorld = map fst (targetWorld t) }
  (Set.toList builtinNames)

warnings :: Env -> [Warning]
warnings = envWarns

envLookup :: Text -> Env -> Maybe Expr
envLookup n = Map.lookup n . envMap

envInsert :: Text -> Expr -> Env -> Env
envInsert n v env = env { envMap = Map.insert n v (envMap env)
                         , envFVCache = Set.union (exprFreeVars v) (envFVCache env) }

envDelete :: Text -> Env -> Env
envDelete n env = env { envMap = Map.delete n (envMap env), envScope = Set.insert n (envScope env) }

-- | Whether a name means the builtin of that name: not a definition, a
-- parameter or a local binding that shadows it (a prelude copy, _S<n>_name,
-- is the prelude's own use of the builtin)
isBuiltinRef :: Env -> Text -> Bool
isBuiltinRef env n
  | stripShadowPrefix n /= n, not ("M_" `T.isPrefixOf` stripShadowPrefix n) = True
  | otherwise = case envLookup n env of
      Just (Builtin _) -> True
      _ -> False

envIsRec :: Text -> Env -> Bool
envIsRec n = Set.member n . envRec

envMarkImpure :: Text -> Env -> Env
envMarkImpure n env = env { envImpure = Set.insert n (envImpure env) }

envIsImpure :: Text -> Env -> Bool
envIsImpure n = Set.member n . envImpure

envAddWarning :: Warning -> Env -> Env
envAddWarning w env = env { envWarns = w : envWarns env }

envInsertType :: Text -> Expr -> Env -> Env
envInsertType n t env = env { envTypes = Map.insert n t (envTypes env) }

envInsertTrait :: Text -> Expr -> Env -> Env
envInsertTrait n t env = env { envTraits = Map.insert n t (envTraits env) }

-- ── Core properties ───────────────────────────────────────────────

-- | Maximum reduction depth. Limits the number of name lookups and
-- beta reductions per reduction chain. Prevents infinite recursion
-- during partial evaluation.
maxDepth :: Int
maxDepth = 128

minRecDepth :: Int
minRecDepth = 8

-- | exprSize above which a named function is not inlined into a call whose
-- argument is not known at compile time. Copying bodies into every call
-- site gains little there and makes the generated C (and the C compiler's
-- time) grow with each copy; much lower, though, and helpers like reverse
-- stop being inlined, leaving the lambdas they pass to fold as closures.
-- MILANG_INLINE=n sets it (0: only where known arguments fold the body;
-- higher: fewer calls, more code), to measure where between code size and
-- calls a program is best placed.
{-# NOINLINE maxInlineSize #-}
maxInlineSize :: Int
maxInlineSize = unsafePerformIO $ do
  v <- lookupEnv "MILANG_INLINE"
  pure (maybe 60 (\x -> maybe 60 (max 0) (readMaybe x)) v)


-- | Maximum number of times a single recursive function may be unrolled
-- during one reduction chain: a backstop. Unrolling stops first where the
-- arguments grow (see growing); this bounds a countdown that does not end
-- soon (range 0 100000, when the interpreter has not run it).
maxRecUnrolls :: Int
maxRecUnrolls = 16

-- | Maximum recursive unrollings for functions whose body contains Splice.
-- Splice is a compile-time operation with no runtime representation, so
-- splice-using functions must be fully unrolled.  We allow a generous
-- budget since the recursion is bounded by the (finite) input data.
maxSpliceUnrolls :: Int
maxSpliceUnrolls = 64

-- | The parameters a function's body matches on directly (x -> ...).
matchedParams :: Expr -> Set.Set Text
matchedParams fn = go (snd (collectLams fn))
  where
    go (Case (Name p) _) = Set.singleton p
    go (With b _) = go b
    go _ = Set.empty

-- | Size limit of a recursive function unrolled over a list of known length
-- (fold, reverse, concat and the like are well below it).
maxSpineFnSize :: Int
maxSpineFnSize = 120

-- | A list whose spine (Cons cells ending in Nil) is known at compile
-- time, whatever its elements. The empty list counts only when asked
-- (within an unrolling it already started: the last step of fold f z [x]).
knownSpine :: Bool -> Expr -> Bool
knownSpine allowNil = go (0 :: Int)
  where
    go 0 (With r _) = go 0 r
    go k (Record "Nil" _) = k > 0 || allowNil
    go k (Record "Cons" bs) =
      maybe False (go (k + 1)) (lookup "tail" [ (bindName b, bindBody b) | b <- bs ])
    go _ _ = False

-- | Whether a recursive function's arguments grow from an earlier
-- unrolling's to these: each of an earlier one's is embedded in this one's
-- (homeomorphic embedding, the supercompiler's whistle: x is in y as it
-- is, or in a part of y). Unrolling on stops then: it would not end, or
-- end only by the count. Arguments that shrink (a list's tail) go on; a
-- number is taken to embed any other (a counter counts on, toward no end
-- known at compile time: one that ends was run by the interpreter). The
-- functions among the arguments (a fold's step) are left out: the same
-- in every unrolling, they say nothing of growth.
growing :: [[Expr]] -> [Expr] -> Bool
growing hist args
  | sum (map exprSize (data_ args)) > maxWhistleSize = True
  | otherwise = any (\h -> length h == length args && and (zipWith embeds (data_ h) (data_ args))) hist
  where data_ = filter (not . isLamValue)

-- | Data arguments larger than this, in all (nodes), are taken to grow:
-- the test costs their sizes multiplied, at each recursive call
maxWhistleSize :: Int
maxWhistleSize = 200

-- | x is embedded in y: as it is (each part in the same part), or in a
-- part of y. Decided for each pair of their parts once, in a table: the
-- test as written, without, is exponential.
embeds :: Expr -> Expr -> Bool
embeds x0 y0 = emb 0 0
  where
    xs = nodes x0
    ys = nodes y0
    nx = Seq.length xs
    ny = Seq.length ys
    table = Seq.fromFunction nx (\i -> Seq.fromFunction ny (\j -> embAt i j))
    emb i j = Seq.index (Seq.index table i) j
    embAt i j = let (_, _, ycs) = Seq.index ys j
                in couples i j || any (emb i) ycs
    couples i j =
      let (a, acs, _) = Seq.index xs i
          (b, bcs, _) = Seq.index ys j
      in case (a, b) of
        (IntLit _, IntLit _) -> True
        (FloatLit _, FloatLit _) -> True
        (SizedInt {}, SizedInt {}) -> True
        (SizedFloat {}, SizedFloat {}) -> True
        _ | Just ka <- shape a, Just kb <- shape b ->
              ka == kb && length acs == length bcs && and (zipWith emb acs bcs)
          | otherwise -> a == b
    -- (a node's shape, when its parts are matched part by part: the
    -- constructor and what it carries besides its parts)
    shape e = case e of
      App _ _ -> Just "app"
      BinOp o _ _ -> Just ("op " <> o)
      Lam _ _ -> Just "lam"
      FieldAccess _ f -> Just ("field " <> f)
      Record t bs -> Just ("rec " <> t <> " " <> T.unwords (map bindName bs))
      With _ _ -> Just "with"
      Case _ as -> Just ("case " <> T.pack (show (length as)))
      ListLit vs -> Just ("list " <> T.pack (show (length vs)))
      _ -> Nothing
    -- (the parts matched: as couples compares them)
    partsOf e = case e of
      App f u -> [f, u]
      BinOp _ l r -> [l, r]
      Lam _ u -> [u]
      FieldAccess u _ -> [u]
      Record _ bs -> map bindBody bs
      With u _ -> [u]
      Case u as -> u : [ b | Alt _ _ b <- as ]
      ListLit vs -> vs
      _ -> []
    -- (every part of e, numbered in preorder: the expression, its parts'
    -- numbers (compared by couples), and all its children's (searched: a
    -- binding's body, a guard, too))
    nodes :: Expr -> Seq.Seq (Expr, [Int], [Int])
    nodes e0 = snd (go 0 e0)
      where
        go k e =
          let ps = partsOf e
              others = [ c | c <- exprChildren e, all (/= c) ps ]
              (k', idsRev, acc) = foldl' (\(kk, is, sq) c -> let (kk', sq') = go kk c in (kk', kk : is, sq Seq.>< sq'))
                                         (k + 1, [], Seq.empty) (ps ++ others)
              ids = reverse idsRev
          in (k', (e, take (length ps) ids, ids) Seq.<| acc)

-- | The length of a list whose spine is known
spineLen :: Expr -> Maybe Int
spineLen = go 0
  where
    go k e = case e of
      With r _ | k == 0 -> go k r
      Record "Nil" _ -> Just k
      Record "Cons" bs -> lookup "tail" [ (bindName b, bindBody b) | b <- bs ] >>= go (k + 1)
      _ -> Nothing

-- | The program as it runs: runtime x is x (see reduceD)
stripRuntime :: Expr -> Expr
stripRuntime e = case e of
  App (Builtin "runtime") x -> stripRuntime x
  _ -> mapChildren stripRuntime e

-- | Whether g names the builtin n (not a binding of the program's that
-- shadows it)
isBuiltinCall :: Text -> Env -> Expr -> Bool
isBuiltinCall n env g = case g of
  Name m -> stripShadowPrefix m == n && (isBuiltinRef env m || envLookup m env == Nothing)
  Builtin m -> m == n
  _ -> False

-- | comptime x (see reduceD): x reduced; or, if it is not known yet but
-- needs nothing of the program's run, run by the interpreter
comptimeFn :: Int -> Env -> Double -> Expr -> Expr
comptimeFn d env effort x =
  let r = forceThunk d env (reduceD d env x)
  in if comptimeDone r then r
     else case comptimeBlockers env r of
       bs@(_ : _) -> Error ("comptime: needs what is known only when the program runs: "
                            <> T.intercalate ", " (map sourceNameOf bs))
       [] -> case closedDeps env r of
         Nothing -> Error "comptime: could not be computed at compile time (it calls C, or reads an import or a quote the interpreter cannot run)"
         Just deps -> case comptimeEval env effort (With r deps) of
           Right v -> v
           Left why -> Error ("comptime: " <> why)

-- | Done at compile time: data (a value of numbers, strings, records,
-- lists) or a function
comptimeDone :: Expr -> Bool
comptimeDone e = isConcrete e || isLamValue e || case e of
  Record _ bs -> all (comptimeDone . bindBody) bs
  ListLit es -> all comptimeDone es
  _ -> False

-- | The names in e that are known only when the program runs: parameters
-- (world, an argument), what is computed from world, and runtime's
comptimeBlockers :: Env -> Expr -> [Text]
comptimeBlockers env e = nub (go e)
  where
    go x = case x of
      App (Builtin "runtime") _ -> ["runtime"]
      _ -> [ v | v <- Set.toList (exprFreeVars x), blocks v ]
           ++ concatMap go [ c | c@(App (Builtin "runtime") _) <- universe x ]
    blocks v = v == "world" || envIsImpure v env || case envLookup v env of
      Just (Name m) -> m == v
      Nothing -> isNothing (lookupPrim (stripShadowPrefix v)) && not (isUpperName v)
                 && stripShadowPrefix v `notElem` ["reflect", "reflectWith", "runtime", "comptime", "comptimeWith"]
                 && not (isBuiltinRef env v)
      _ -> False
    isUpperName v = case T.uncons v of
      Just (c, _) -> c >= 'A' && c <= 'Z'
      Nothing -> False
    universe x = x : concatMap universe (exprChildren x)

-- | A name as the program wrote it (a module's copy: _S<n>_M_f is f)
sourceNameOf :: Text -> Text
sourceNameOf n = case T.stripPrefix "_S" n of
  Just rest | (ds, r) <- T.span (`elem` ['0' .. '9']) rest, not (T.null ds), Just r' <- T.stripPrefix "_" r ->
    sourceNameOf (maybe r' id (T.stripPrefix "M_" r'))
  _ -> n

-- | What the compiler did at compile time for a binding, noted for
-- --explain
data ExplainEvent
  = ExplainEval !Text !Int64 !Bool     -- a call the interpreter ran: the
                                       -- function, what it allocated, done
  | ExplainComptime !Int64 !Bool       -- a comptime the interpreter ran
  | ExplainUnroll !Text !Int           -- an unrolling of a recursive
                                       -- function: the depth it reached
  | ExplainStopped !Text !Text         -- unrolling stopped: the function, why
  | ExplainTime !Double                -- the binding's own reduction (CPU
                                       -- seconds, not its dependencies')
  | ExplainCachedTime !Double          -- an ExplainTime of a module loaded
                                       -- from the module cache: the time
                                       -- reducing it took when it was cached
  deriving (Show, Generic)

-- | For --explain, a top-level binding's reduction forced and timed when
-- its value is first needed: its own time, less that of the bindings it
-- needed (timed themselves)
timedBinding :: Bool -> Text -> Expr -> Expr
timedBinding top name r
  | not top = r
  | otherwise = unsafePerformIO $ do
      on <- readIORef explainOn
      if not on then pure r else do
        atomicModifyIORef' explainNested (\st -> (0 : st, ()))
        t0 <- getCPUTime
        _ <- evaluate (exprSize r)
        t1 <- getCPUTime
        inner <- atomicModifyIORef' explainNested (\st -> case st of
          c : rest -> (rest, c)
          [] -> ([], 0))
        let dt = fromIntegral (t1 - t0) / 1e12 :: Double
        atomicModifyIORef' explainNested (\st -> case st of
          c : rest -> (c + dt : rest, ())
          [] -> ([], ()))
        noteExplain name (ExplainTime (dt - inner))
        pure r
{-# NOINLINE timedBinding #-}

{-# NOINLINE explainNested #-}
explainNested :: IORef [Double]
explainNested = unsafePerformIO (newIORef [])

{-# NOINLINE explainOn #-}
explainOn :: IORef Bool
explainOn = unsafePerformIO (newIORef False)

{-# NOINLINE explainLog #-}
explainLog :: IORef [(Text, ExplainEvent)]
explainLog = unsafePerformIO (newIORef [])

-- | Note what happened for --explain (nothing unless it is on)
setExplain :: Bool -> IO ()
setExplain = writeIORef explainOn

noteExplain :: Text -> ExplainEvent -> IO ()
noteExplain owner ev = do
  on <- readIORef explainOn
  when on $ atomicModifyIORef' explainLog (\l -> ((owner, ev) : l, ()))

-- | x, having noted ev (for pure code)
explained :: Text -> ExplainEvent -> a -> a
explained owner ev x = unsafePerformIO (noteExplain owner ev >> pure x)
{-# NOINLINE explained #-}

-- | What reducing a module left in the reducer's logs and budgets, kept
-- with it in the module cache: replayed when it is loaded from there, a
-- compilation reports, warns and spends as it would reducing it again.
-- (The evaluation memo is not kept: its entries name the module's
-- functions as the module does, as the program's calls do not.)
data ReduceLog = ReduceLog
  { rlExplain    :: [(Text, ExplainEvent)]  -- newest first, as explainLog
  , rlFailures   :: [(Text, Text)]          -- newest first, as evalFailures
  , rlOverBudget :: [(Text, Short)]         -- newest first, as evalOverBudget
  , rlSpent      :: Map.Map Text Int64      -- added to evalSpent, by binding
  , rlSpentTotal :: !Int64
  , rlTooBig     :: Set.Set (Text, Text)    -- added to evalTooBig
  } deriving (Show, Generic)

-- | Run act (which forces a module's reduction), and what it added to the
-- logs and budgets. What --explain notes is noted whether or not it is on,
-- for a compilation that explains to find it in the cache; the logs go on
-- as they were, with what act added when it is noted.
captureReduceLog :: IO a -> IO (a, ReduceLog)
captureReduceLog act = do
  on <- readIORef explainOn
  ex0 <- atomicModifyIORef' explainLog (\l -> ([], l))
  fa0 <- atomicModifyIORef' evalFailures (\l -> ([], l))
  ob0 <- atomicModifyIORef' evalOverBudget (\l -> ([], l))
  (m0, t0) <- readIORef evalSpent
  tb0 <- readIORef evalTooBig
  writeIORef explainOn True
  r <- act
  writeIORef explainOn on
  ex <- atomicModifyIORef' explainLog (\l -> (if on then l ++ ex0 else ex0, l))
  fa <- atomicModifyIORef' evalFailures (\l -> (l ++ fa0, l))
  ob <- atomicModifyIORef' evalOverBudget (\l -> (l ++ ob0, l))
  (m1, t1) <- readIORef evalSpent
  tb1 <- readIORef evalTooBig
  let spent = Map.filter (/= 0) (Map.unionWith (+) m1 (Map.map negate m0))
  pure (r, ReduceLog ex fa ob spent (t1 - t0) (Set.difference tb1 tb0))

-- | A cached module's log, as though it had been reduced here (its times
-- marked as the cache's)
replayReduceLog :: ReduceLog -> IO ()
replayReduceLog rl = do
  on <- readIORef explainOn
  let cached (o, ev) = case ev of
        ExplainTime t -> (o, ExplainCachedTime t)
        _ -> (o, ev)
  when on $ atomicModifyIORef' explainLog (\l -> (map cached (rlExplain rl) ++ l, ()))
  atomicModifyIORef' evalFailures (\l -> (rlFailures rl ++ l, ()))
  atomicModifyIORef' evalOverBudget (\l -> (rlOverBudget rl ++ l, ()))
  atomicModifyIORef' evalSpent (\(m, t) -> ((Map.unionWith (+) m (rlSpent rl), t + rlSpentTotal rl), ()))
  atomicModifyIORef' evalTooBig (\x -> (Set.union x (rlTooBig rl), ()))

-- | What was noted, oldest first
takeExplain :: IO [(Text, ExplainEvent)]
takeExplain = reverse <$> atomicModifyIORef' explainLog (\l -> ([], l))

-- | Run a closed expression for comptime, with effort times a large
-- call's budget: its value as code, or why not
comptimeEval :: Env -> Double -> Expr -> Either Text Expr
comptimeEval env effort e = unsafePerformIO $ do
  let budget = round (fromIntegral (16 * gib :: Int64) * max 1 evalEffort * effort) :: Int64
      reflectHook mo f = pure $ do
        code <- valueToCode f
        case reflectHere maxDepth env mo code of
          r@(Record "Reflected" _) -> exprToValue r
          _ -> Nothing
  (r, used, exhausted, failure, stopped) <- evalClosed budget reflectHook e
  atomicModifyIORef' evalSpent (\(m, t) -> ((Map.insertWith (+) (envOwner env) used m, t + used), ()))
  noteExplain (envOwner env) (ExplainComptime used (isJust r))
  pure $ case r of
    Just v | Just c <- valueToCode v -> Right c
           | otherwise -> Left "its value has no form in the program (a C value, or a function made at run time)"
    Nothing
      | exhausted -> Left ("it needs more than its budget, " <> T.pack (allocSize budget) <> " of allocation (comptimeWith (effort = n) gives n times as much)")
      | Just msg <- failure -> Left ("it fails: " <> msg)
      | otherwise -> Left ("the compile-time interpreter could not run it: " <> stopped)

-- | Check whether an expression tree contains Splice nodes.
-- Splices inside Quote are excluded — they are resolved by the Quote
-- reducer, not by function unrolling.
containsSplice :: Expr -> Bool
containsSplice (Splice _)       = True
containsSplice (Quote _)        = False
containsSplice (App f x)        = containsSplice f || containsSplice x
containsSplice (Lam _ b)        = containsSplice b
containsSplice (BinOp _ l r)    = containsSplice l || containsSplice r
containsSplice (Record _ bs)    = any (containsSplice . bindBody) bs
containsSplice (Case e alts)    = containsSplice e
                                   || any (\(Alt _ g b) ->
                                        containsSplice b
                                        || maybe False containsSplice g) alts
containsSplice (With e bs)      = containsSplice e
                                   || any (containsSplice . bindBody) bs
containsSplice (FieldAccess e _) = containsSplice e
containsSplice (Thunk e)        = containsSplice e
containsSplice (ListLit es)     = any containsSplice es
containsSplice _                = False

-- | Approximate AST node count. Used to detect growing arguments in
-- recursive function specialization.
exprSize :: Expr -> Int
exprSize (IntLit _)      = 1
exprSize (FloatLit _)    = 1
exprSize (SizedInt {})   = 1
exprSize (SizedFloat {}) = 1
exprSize (StringLit _)   = 1
exprSize (Name _)        = 1
exprSize (Builtin _)     = 1
exprSize (Error _)       = 1
exprSize (BinOp _ l r)   = 1 + exprSize l + exprSize r
exprSize (App f x)       = 1 + exprSize f + exprSize x
exprSize (Lam _ b)       = 1 + exprSize b
exprSize (Record _ bs)   = 1 + sum (map (exprSize . bindBody) bs)
exprSize (With e bs)     = exprSize e + sum (map (exprSize . bindBody) bs)
exprSize (Namespace bs)  = 1 + sum (map (exprSize . bindBody) bs)
exprSize (Case s as)     = 1 + exprSize s + sum (map (exprSize . altBody) as)
exprSize (FieldAccess e _) = 1 + exprSize e
exprSize (Thunk e)       = 1 + exprSize e
exprSize (Splice e)      = 1 + exprSize e
exprSize _               = 1

-- Debug: global reduction counter
isResidual :: Expr -> Bool
isResidual (IntLit _)      = False
isResidual (FloatLit _)    = False
isResidual (SizedInt {})   = False
isResidual (SizedFloat {}) = False
isResidual (StringLit _)   = False
isResidual (Builtin _)     = False
isResidual (Record _ bs)   = any (isResidual . bindBody) bs
isResidual _               = True

-- | A function with the bindings it uses (a module's function, read from
-- outside the module)
withFn :: Expr -> Bool
withFn (With b _) = case b of
  Lam _ _ -> True
  _ -> withFn b
withFn _ = False

isConcrete :: Expr -> Bool
isConcrete (IntLit _)      = True
isConcrete (FloatLit _)    = True
isConcrete (SizedInt {})   = True
isConcrete (SizedFloat {}) = True
isConcrete (StringLit _)   = True
isConcrete (Lam _ _)       = True
-- isConcrete: Builtin is intentionally NOT concrete to prevent the Name
-- handler from inlining it in all contexts. Builtins are handled via
-- tryBuiltin1 and normBuiltinApp in reduceApp instead.
isConcrete (Record _ bs)   = all (isConcrete . bindBody) bs
isConcrete (Namespace bs)  = all (isConcrete . bindBody) bs
-- (data with the functions a function in it uses around it, as the
-- interpreter gives a record holding a closure: a value, as a lambda is)
isConcrete (With r ws)     = isConcrete r && not (null ws) && all (\w -> bindDomain w == Value && null (bindParams w) && isLamValue (bindBody w)) ws
isConcrete (CFunction {})  = True
isConcrete _               = False

-- | An argument the interpreter can be given: a concrete value, which may
-- come with the definitions it uses bound around it (a module's function:
-- an operator extended for records; what reflect makes of one)
knownArg :: Expr -> Bool
knownArg e = case e of
  Record _ bs -> all (knownArg . bindBody) bs
  Namespace bs -> all (knownArg . bindBody) bs
  With b bs -> knownArg b && all (knownArg . bindBody) bs
  _ -> isConcrete e

-- | The number of parameters of a function value
fnArity :: Expr -> Int
fnArity e = case e of
  Lam _ b -> 1 + fnArity b
  With b _ -> fnArity b
  _ -> 0

-- | A function value: a lambda, or one with the definitions it uses bound
-- around it
isLamValue :: Expr -> Bool
isLamValue e = case e of
  Lam _ _ -> True
  With b _ -> isLamValue b
  _ -> False

isWorldTainted :: Env -> Expr -> Bool
isWorldTainted env expr =
  let fvs = exprFreeVars expr
  in "world" `Set.member` fvs || any (`envIsImpure` env) (Set.toList fvs)

-- | True if evaluating the expression runs an effect: a C function call,
-- a call through `world`, or a call of a function marked impure. Function
-- bodies (lambdas), quoted code and thunks are not run by evaluating them.
-- The reducer must not drop or duplicate such an expression.
hasEffect :: Env -> Expr -> Bool
hasEffect env e = case e of
  Lam _ _ -> False
  Quote _ -> False
  Thunk _ -> False
  App _ _ | effectfulCall env e -> True
  _ -> any (hasEffect env) (exprChildren e)

-- | Like hasEffect, but also looking inside function bodies: whether calling
-- a function defined by the expression may run an effect.
mayCallEffect :: Env -> Expr -> Bool
mayCallEffect env e = case e of
  Quote _ -> False
  App _ _ | effectfulCall env e -> True
  _ -> any (mayCallEffect env) (exprChildren e)

effectfulCall :: Env -> Expr -> Bool
effectfulCall env e = case fst (collectApp e) of
  CFunction {} -> True
  h | cFunctionRef h -> True
  h -> case root h of
    Just n -> n == "world" || (envIsImpure n env && not (isPureTrait n env))
    Nothing -> False
  where root (Name n) = Just n
        root (FieldAccess x _) = root x
        root _ = Nothing
        -- a C function reached by name (lib.f, or a name bound to one), as
        -- in an expression not reduced yet
        cFunctionRef x = case resolve x of
          Just CFunction {} -> True
          _ -> False
        resolve (Name n) = envLookup n env
        resolve (FieldAccess x f) = case resolve x of
          Just (Namespace bs) -> fieldOf f bs
          Just (Record _ bs) -> fieldOf f bs
          _ -> Nothing
        resolve _ = Nothing
        fieldOf f bs = case [bindBody b | b <- bs, bindName b == f] of
          (v : _) -> Just v
          [] -> Nothing

collectApp :: Expr -> (Expr, [Expr])
collectApp = go []
  where go acc (App f x) = go (x : acc) f
        go acc e         = (e, acc)

-- | Unwrap a chain of Lam constructors into param names and inner body.
collectLams :: Expr -> ([Text], Expr)
collectLams (Lam p body) = let (ps, b) = collectLams body in (p:ps, b)
collectLams e            = ([], e)

-- | True if the expression is a CFunction applied to at least one argument
-- (i.e., an actual C function call, not just a reference to the function).
isCFunctionCall :: Expr -> Bool
isCFunctionCall e = case collectApp e of
  (CFunction {}, _:_) -> True
  _ -> False

-- | True if a name has a :~ [pure] trait annotation, allowing inlining
-- of its value even when it's a CFunction call.
isPureTrait :: Text -> Env -> Bool
isPureTrait n env = case Map.lookup n (envTraits env) of
  Just traitExpr -> "pure" `Set.member` resolveEffects Map.empty traitExpr
  Nothing -> False

isOperatorName :: Text -> Bool
isOperatorName t = not (T.null t) && T.all (`elem` ("+-*/^<>=!&|@%?:" :: String)) t

-- ── Main reduce ───────────────────────────────────────────────────

-- | Top-level reduce: returns (reduced expr, warnings).
-- Type/trait checking is integrated into the unified reduction pass.
reduce :: Env -> Expr -> (Expr, [Warning])
reduce = reduceWith id

-- | Reduce a whole program: like reduce, with its imported modules'
-- functions hoisted to the top level (hoistModules). Not for a module
-- being loaded, whose exports are taken from its own bindings.
reduceProgram :: Env -> Expr -> (Expr, [Warning])
reduceProgram = reduceWith (pruneUnreached . hoistModules)

reduceWith :: ([Binding] -> [Binding]) -> Env -> Expr -> (Expr, [Warning])
reduceWith prep env e = case e of
  Namespace _ ->
    let allBs = prep (expandSpreads (nsBindings e))
        letNames = Set.fromList [bindName b | b <- allBs]
        envWithLet = env { envLetBound = Set.union letNames (envLetBound env), envDone = Map.empty }
        env' = evalBindings maxDepth envWithLet allBs
        expanded = concatMap expandUnion allBs
        (valueBs, annotBs) = partitionBindings expanded
        mergedValues = mergeOpenDefs valueBs
        valBs' = keptBindings maxDepth env' mergedValues
        annBs' = map (reduceBind maxDepth env') annotBs
    in (Namespace (valBs' ++ annBs'), reverse (envWarns env'))
  _ -> (reduceD maxDepth env e, [])
  where
    nsBindings (Namespace bs) = bs
    nsBindings _ = []

-- | Reduce an expression within an env, returning the updated env, result, and warnings.
-- Used by the REPL to accumulate state across inputs.
reduceWithEnv :: Env -> Expr -> (Env, Expr, [Warning])
reduceWithEnv env e = case e of
  Namespace _ ->
    let allBs = expandSpreads (nsBindings e)
        letNames = Set.fromList [bindName b | b <- allBs]
        envWithLet = env { envLetBound = Set.union letNames (envLetBound env), envDone = Map.empty }
        env' = evalBindings maxDepth envWithLet allBs
        expanded = concatMap expandUnion allBs
        (valueBs, annotBs) = partitionBindings expanded
        mergedValues = mergeOpenDefs valueBs
        valBs' = keptBindings maxDepth env' mergedValues
        annBs' = map (reduceBind maxDepth env') annotBs
    in (env', Namespace (valBs' ++ annBs'), reverse (envWarns env'))
  _ -> (env, reduceD maxDepth env e, [])
  where
    nsBindings (Namespace bs) = bs
    nsBindings _ = []

reduceD :: Int -> Env -> Expr -> Expr
reduceD d _ e | d <= 0 = e   -- hard depth stop

reduceD _ _ e@(IntLit _)      = e
reduceD _ _ e@(FloatLit _)    = e
reduceD _ _ e@(SizedInt {})   = e
reduceD _ _ e@(SizedFloat {}) = e
reduceD _ _ e@(StringLit _)   = e
reduceD _ _ e@(Builtin _)    = e
reduceD _ _ e@(Error _)       = e

reduceD d env (Name n) =
    case envLookup n env of
      Just (Name m) | m == n -> Name n  -- self-reference; don't recurse
      Just (Name m) | d <= 0 -> Name m  -- depth limit: substitute but don't recurse
      Just (Name m) -> reduceD (d - 1) env (Name m)  -- follow name aliases
      -- A recursive function bound in this program (not a parameter) stays a
      -- reference: its env value may be its unreduced definition (bindings
      -- in a cycle are entered before they are reduced), and a copy of that
      -- used as a value, e.g. stored in a list, would keep calls of if/&&
      -- unexpanded, which compiled code cannot pass arguments to lazily.
      Just (Lam _ _) | n `Set.member` envRec env, n `Set.member` envLetBound env -> Name n
      -- Likewise a record that refers to itself ({even = \n -> ... r.odd ...}):
      -- inlining it would copy it into its own fields without end.
      -- (Modules, __mod_*__, are not bindings at run time: they stay inlined.)
      Just v | recordLike v, n `Set.member` envRec env, n `Set.member` envLetBound env
             , not ("__mod_" `T.isPrefixOf` n) -> Name n
      Just val@(Lam _ _) -> val
      -- With-wrapped Lam: safe to inline — functions are values, not
      -- side-effectful computations, so duplicating them is harmless.
      -- This enables applying functions extracted from namespaces via
      -- FieldAccess (e.g. p.len from import "prelude").
      Just val@(With (Lam _ _) _) -> val
      -- (and data with the functions a function in it uses around it, as
      -- the interpreter gives a record holding a closure: a value, its
      -- fields read where it is used)
      Just val@(With r ws) | isConcrete r, all (isLamValue . bindBody) ws -> val
      Just val@(Namespace _) -> val
      Just val | isConcrete val -> if d <= 0 then val else reduceD (d - 1) env val
      -- Non-concrete value from a With/let binding: keep as Name so the
      -- runtime evaluates it once (prevents duplicating FFI side effects).
      Just _ | n `Set.member` envLetBound env -> Name n
      -- Non-concrete FFI call result: keep as Name to prevent duplicating
      -- side-effectful C function calls (even from lambda parameters).
      -- Functions annotated :~ [pure] are exempt and may be freely inlined.
      Just val | isCFunctionCall val, not (isPureTrait n env) -> Name n
      -- A function marked runtime: called by name, as a builtin is, not
      -- inlined (code reflected later, by the interpreter, a library's
      -- kernel made in a fold, calls gpu.mgGpu_read by name, as the
      -- shader compiler knows it)
      Just (App (Builtin "runtime") f) | isLamValue f -> Name n
      Just val | d <= 0 -> val  -- depth limit: return value without further reduction
      Just val -> reduceD (d - 1) env val
      Nothing
        | isOperatorName n -> Lam "_a" (Lam "_b" (BinOp n (Name "_a") (Name "_b")))
        | not (T.null n) && isUpper (T.head n) ->
            -- Auto-constructor: bare uppercase name becomes zero-arg record
            Record n []
        | otherwise -> Name n

reduceD d env (BinOp "<-" l r) =
  let l' = forceThunk d env (reduceD d env l)
      r' = reduceD d env r
  in reduceRecordUpdate l' r'

-- A builtin operator defined (extended) in scope is a call of that
-- definition, which falls back to the primitive
reduceD d env (BinOp op l r)
  | op `elem` openOperators, Just v <- envLookup op env, not (isBuiltinValue v) =
      -- (an extension that only matches constructors leaves numbers to the
      -- primitive: _opOr says so, for code that knows its operands are
      -- numbers to use the primitive directly)
      if numbersFallThrough op v
        then reduceD d env (opOr op l r)
        else reduceD d env (App (App (Name op) l) r)
  where isBuiltinValue v = case v of
          Builtin _ -> True
          _ -> False
reduceD d env (BinOp op l r) =
  let l' = forceThunk d env (reduceD d env l)
      r' = forceThunk d env (reduceD d env r)
      result = reduceBinOp op l' r'
  in case result of
    BinOp op' _ _ | op' == op ->
      case envLookup op env of
        -- An operator with quoted (lazy) parameters, like || and &&, gets
        -- its operands as written: quoting an already-reduced operand
        -- (e.g. the case an inner || became) and splicing it back loses
        -- its patterns.
        Just fn | hasQuotedParam fn -> reduceD d env (App (App fn l) r)
        Just fn -> reduceD d env (App (App fn l') r')
        Nothing -> result
    _ -> result
  where
    hasQuotedParam fn = case fn of
      Lam p1 (Lam p2 _) -> isQuotedParam p1 || isQuotedParam p2
      With inner _      -> hasQuotedParam inner
      _                 -> False

-- compiles #(expr): whether expr compiles here (True or False, at compile
-- time): its names are bound, the modules and records it reads have the
-- fields it reads, the world capabilities it uses exist, and its operands'
-- types fit. Other errors in it are not caught: they are reported where
-- the code is used.
reduceD d env (App f x)
  | isCompilesRef f = case x of
      Quote q -> Record (if compilesHere d env q then "True" else "False") []
      _ -> Error "compiles takes quoted code: compiles #(expr)"
  where
    isCompilesRef g = case g of
      Name n -> stripShadowPrefix n == "compiles"
                && (isBuiltinRef env n || envLookup n env == Nothing)
      Builtin "compiles" -> True
      _ -> False

-- reflect f: f's code after partial evaluation, at compile time, as data:
-- code (the quoted function), env (a record of the values its free names
-- have at run time) and defs (the quoted functions it calls that were not
-- inlined, recursive ones, with those they call in turn). f must be a
-- function known at compile time.
reduceD d env (App f x)
  | isReflectRef f = reflectFn d env { envKeep = KeepNone } (forceThunk d env (reduceD d env x))
  -- (a module's function reflected for reflectWith: as it chose, see
  -- reflectFn)
  | Builtin "_reflectKeeping" <- f = reflectFn d env (forceThunk d env (reduceD d env x))
  where
    isReflectRef g = case g of
      Name n -> stripShadowPrefix n == "reflect"
                && (isBuiltinRef env n || envLookup n env == Nothing)
      Builtin "reflect" -> True
      _ -> False

-- reflectWith opts f: reflect f, with options: inline, a function given a
-- summary of each helper f calls (not recursive ones, kept in defs as
-- with reflect), saying whether to inline it (1) or keep its calls as
-- calls, its code in defs (0). See reflectWithFn.
reduceD d env (App (App g opts) x)
  | isReflectWithRef env g = reflectWithFn d env (reduceD d env opts) (forceThunk d env (reduceD d env x))

-- runtime x: x, taken as not known at compile time: the reducer does not
-- look into it (no folding, unrolling or inlining on what it is), nor does
-- the interpreter running calls at compile time. The program has x as it
-- is (see stripRuntime). runtime f, a function: its calls stay calls.
reduceD d env (App f x)
  | isBuiltinCall "runtime" env f = App (Builtin "runtime") (reduceD d env x)

-- __import at path opts: an import whose path or options are computed
-- (the import resolver left it so, see Main's resolveExpr; at names the
-- file it is written in). Resolved here, once path and options are known:
-- the module it names, as a literal import gives. Until then (path a
-- parameter of a function not yet inlined) it stays, and left in the
-- program it is an error (Main's importErrors).
reduceD d env (App (App (App (Builtin "__import") at) p) o) =
  let p' = forceThunk d env (reduceD d env p)
      o' = forceThunk d env (reduceD d env o)
      residual = App (App (App (Builtin "__import") at) p') o'
  in case (at, p', importOptions d env o') of
       (_, Error _, _) -> p'
       (StringLit from, StringLit path, Just opts) ->
         let (annot, rest) = partition ((== "annotate") . bindName) opts
             ns = runImportHook from path rest
         in case (ns, annot) of
              (Namespace _, a : _) -> reduceApp d env (App (Name "__ffi_apply") (reduceD d env (bindBody a))) ns
              _ -> reduceD d env ns
       _ -> residual

-- comptime x: x computed at compile time, or a compile error saying what
-- it needs that is known only when the program runs. What the reducer does
-- not fold, the interpreter runs, with a budget of its own (comptimeWith
-- (effort = n) x: n times the budget).
reduceD d env (App f x)
  | isBuiltinCall "comptime" env f = comptimeFn d env 1 x
reduceD d env (App (App f o) x)
  | isBuiltinCall "comptimeWith" env f =
      case reduceFieldAccess (forceThunk d env (reduceD d env o)) "effort" of
        IntLit n | n > 0 -> comptimeFn d env (fromIntegral n) x
        FloatLit n | n > 0 -> comptimeFn d env n x
        _ -> Error "comptimeWith takes (effort = n), n a number above 0, known at compile time"

reduceD d env0 (App f x) =
  -- (a function comes after this call's argument: only this call's own
  -- function is reduced knowing it)
  let later = envLater env0
      env = if null later then env0 else env0 { envLater = [] } in
  -- Check for single-arg builtins by name before env lookup (e.g. len on strings).
  -- The reduced argument is shared with the paths below, so a builtin that
  -- can't fold doesn't cost a second reduction of its argument (which made
  -- nested builtin calls exponential).
  let xr = reduceArg d (case f of
                         FieldAccess _ "try" -> env { envTried = True }
                         _ -> env) x in
  -- (not when the argument has an effect: len [c.f 1, c.f 2] must still
  -- make both calls)
  let pureArg = not (hasEffect env xr) in
  case f of
    Name n    | pureArg, isBuiltinRef env n, Just r <- tryBuiltin1 (stripShadowPrefix n) xr -> r
    Builtin n | pureArg, Just r <- tryBuiltin1 n xr -> r
    _ -> case collectApp (App f x) of
      (Name n0, args) | n <- resolveAlias env n0, envIsRec n env ->
        let args' = map (reduceArg d env) (init args) ++ [xr]
            unrolls = Map.findWithDefault 0 n (envRecUnrolls env)
        in case envLookup n env of
          Just fn ->
            -- Splice is a compile-time operation with no runtime
            -- representation, so functions whose body contains Splice must
            -- be fully unrolled.  Bypass the growth test and allow more
            -- iterations when splices are present.
            let hasSplice = containsSplice fn
                effMaxUnrolls = if hasSplice then maxSpliceUnrolls
                                             else maxRecUnrolls
                closedCall = foldl App (Name n) args'
                concreteArgs = all isConcrete args'
                -- A list whose length is known (its elements need not be:
                -- concat [x] acc, fold f z [a, b]) also drives the
                -- recursion to its end; such an unrolling is kept only if
                -- it does end (see below).
                -- (only small functions: speculating on a big one, whose
                -- body has recursive calls of its own, multiplies the work)
                spineArgs = not concreteArgs && exprSize fn <= maxSpineFnSize
                              && maybe True (== n) (envSpine env)
                              -- (and short enough to unroll to its end: one
                              -- that is not would be unrolled to the limit
                              -- and thrown away)
                              && any (\(p, a) -> knownSpine (unrolls > 0) a && p `Set.member` matchedParams fn
                                                 && maybe False (<= effMaxUnrolls - unrolls) (spineLen a))
                                     (zip (fst (collectLams fn)) args')
                              && not (any (hasEffect env) args')
                -- (stopped when the arguments grow: an earlier unrolling's
                -- are embedded in these, as an accumulator's are)
                canUnroll = (concreteArgs || spineArgs) && d >= minRecDepth
                              && unrolls < effMaxUnrolls
                              && (hasSplice || not (growing (Map.findWithDefault [] n (envRecArgs env)) args'))
            in case (if all knownArg args' && not hasSplice then evalConstCall d env closedCall else Nothing) of
             -- (functions it gave back are their code as written, with the
             -- values they captured around them: reduced here once)
             Just v | isConcrete v -> v
                    | otherwise -> reduceD d env v
             Nothing -> if canUnroll
               then explained (envOwner env) (ExplainUnroll n (unrolls + 1)) $
                    let (params, body) = collectLams fn
                        nApply = min (length params) (length args')
                        applyParams = take nApply params
                        applyArgs = take nApply args'
                        argFVsUnion = Set.unions (map exprFreeVars applyArgs)
                        capturedSet = Set.intersection argFVsUnion
                                        (Set.fromList applyParams)
                        allNames = Set.unions [ argFVsUnion, exprAllVars body
                                             , Map.keysSet (envMap env) ]
                        (applyParams', body') = if Set.null capturedSet
                          then (applyParams, body)
                          else foldr (\p (ps, b) ->
                            if p `Set.member` capturedSet
                              then let fresh = freshName p (Set.unions
                                         [allNames, Set.fromList ps])
                                   in (fresh:ps, substExpr p (Name fresh) b)
                              else (p:ps, b)) ([], body) applyParams
                        env' = (foldl (\e (p, a) -> envInsert p a e) env
                                      (zip applyParams' applyArgs))
                                 { envRecUnrolls = Map.insertWith (+) n 1
                                                     (envRecUnrolls env)
                                 , envRecArgs = Map.insertWith (++) n [args']
                                                  (envRecArgs env)
                                 , envSpine = if spineArgs then Just n else envSpine env
                                 , envInlined = True }
                        d' = d - nApply
                        result = if nApply < length args'
                           then let base = reduceD d' env' body'
                                in foldl (reduceApp d' env) base (drop nApply args')
                           -- (the parameters still to come are bound by
                           -- lambdas, reduced as such: a name in env equal
                           -- to one of them must not reach the body)
                           else reduceD d' env' (foldr Lam body' (drop nApply params))
                    -- Unrolling is speculative: keep it only when the call
                    -- finished at compile time. A recursion stopped by the
                    -- unroll limit (fold over a long list, sq 30, ...) would
                    -- otherwise leave copies of its body wrapped around a
                    -- residual call: the same run-time work in more code.
                    -- Splice functions must always unroll.
                    -- (Nor one that still names its parameters: reduction
                    -- stopped by depth, maxDepth, leaves a part as written,
                    -- with names bound only in the unrolling.)
                        resultFvs = exprFreeVars result
                        leaks = any (`Set.member` resultFvs) applyParams'
                    in if not leaks && (hasSplice || isConcrete result
                            || (spineArgs && not (n `Set.member` resultFvs)
                                && exprSize result <= 4 * exprSize closedCall + 64))
                         then result
                         else foldl App (Name n) args'
               else if hasSplice && unrolls >= effMaxUnrolls
                    then Error ("splice function " <> n <> " exceeded unroll limit")
                    -- (noted for --explain: unrolling it was possible, but
                    -- stopped here)
                    else if (concreteArgs || spineArgs) && unrolls > 0
                    then explained (envOwner env) (ExplainStopped n
                           (if unrolls >= effMaxUnrolls
                              then "at the unroll limit (" <> T.pack (show effMaxUnrolls) <> ")"
                              else "its arguments grow, or the list it goes over is too long to unroll to its end")) (foldl App (Name n) args')
                    else foldl App (Name n) args'
          Nothing -> foldl App (Name n) args'
      -- A large function given all its arguments, each known (a compiler
      -- run on a constant: a shader, from its function), is run by the
      -- interpreter, when that gives plain data: unfolding it symbolically
      -- leaves what its recursive parts compute (and the code computing
      -- it) to the program.
      (hd, args@(_ : _))
        | not (envReflect env)
        , Just (key, fv) <- calledFn d env hd
        , isLamValue fv
        , fnArity fv == length args
        , largeFn fv
        , args' <- map (reduceArg d env) (init args) ++ [xr]
        , all knownArg args'
        , Just v <- evalConstCallAs False key (exprSize (foldl App (Name key) args')) d env (foldl App fv args') ->
            if isConcrete v then v else reduceD d env v
      _ ->
        let -- (f's function is given x after: whether to inline it
            -- depends on all its arguments (see keepCall). Told from x as
            -- written: reducing it here would reduce what the call may
            -- never use, an if's branches)
            f' = reduceD d (case f of
                              App _ _ -> env { envLater = argKindOf env x : later }
                              _ -> env) f
        in case f' of
          -- With-wrapped function (e.g. module lambda with recursive sibling
          -- bindings): unwrap the With by adding its residual bindings to env,
          -- then re-dispatch so tryBuiltin1 / Lam-app paths can fire.
          With inner bs ->
            let letNames = Set.fromList [bindName b | b <- bs]
                -- Detect recursion, mutual included: a binding on a cycle
                -- of references among the With-siblings (itself included)
                -- is rec. Prevents infinite mutual inlining (e.g. find_font
                -- / try_font). (Only those: a module function calling its
                -- helpers is not recursive, and a rec one is reduced without
                -- sharing its arguments: a big one, given to a helper that
                -- reads it often, was reduced again at every use.)
                recNames = Set.fromList (concat [map fst cyc | CyclicSCC cyc <- stronglyConnComp
                             [ ((n, ()), n, Set.toList (Set.intersection letNames (exprFreeVars (bindBody b))))
                             | b <- bs, let n = bindName b ]])
                           -- (and a definition of a builtin operator, as
                           -- among a module's bindings: its calls stay
                           -- calls, the operator reflect leaves by name)
                           <> Set.fromList [ bindName b | b <- bs, isJust (operatorOf (bindName b)) ]
                env' = foldl (\e b -> envInsert (bindName b) (bindBody b) e) env bs
                env'' = env' { envLetBound = Set.union letNames (envLetBound env')
                             , envRec = Set.union recNames (envRec env') }
                -- (the call's later arguments go with it: whether to
                -- inline inner depends on them too)
                result = reduceD d env'' { envLater = later } (App inner x)
                -- Re-wrap: if result still references With-bound names (e.g.
                -- recursive self-refs after partial application), carry the
                -- bindings forward so they aren't lost to outer-scope shadows.
                -- Use transitive closure: if result references A and A's body
                -- references B (mutual recursion), B must also be carried.
                resultFvs = exprFreeVars result
                directNeeded = Set.intersection resultFvs letNames
                allNeeded = closureNsDeps bs directNeeded letNames
                neededBs = [b | b <- bs, bindDomain b == Value || bindDomain b == Lazy,
                            bindName b `Set.member` allNeeded]
            in if null neededBs then result else With result neededBs
          -- Call-by-name for lambda application: don't evaluate arg until needed.
          -- This prevents divergence in recursive branches (e.g., if cond t e).
          -- Exception: syntactic lambdas are always safe to reduce (they can't
          -- diverge), and must be reduced so their free variables are resolved
          -- before being captured in closures.
          -- A large named function (a module's parse, insert, ...) applied
          -- to an argument not known at compile time stays a call: inlining
          -- would copy its whole body into every call site for no folding.
          -- Lambda arguments still inline (specialising on them pays off),
          -- and so does a module's function read from outside (the
          -- function with the module's bindings it uses).
          -- (Not a function that reflects one given after, as a kernel
          -- does (kernel ins f, ins not known): reflect needs the function
          -- at compile time.)
          -- (reflectWith: a helper its policy keeps stays a call, its code
          -- in defs; unless given all its arguments known, to fold, or a
          -- function, to specialise on)
          Lam _ _ | envReflect env, Name n <- f, keptHelper env n, isNamedFn env f, not (withFn xr)
                  , reflectKeepsCall f' (reducedArgKind xr : later) ->
            App f xr
          -- (Never one with a quoted parameter, as if's #then: quoting is
          -- done where it is inlined; a call would compute every branch.
          -- Nor one that splices: splicing is done at compile time.)
          Lam _ _ | not (envReflect env), isNamedFn env f, not (withFn xr), sizeExceeds maxInlineSize f'
                  , not (quotesParams f'), not (containsSplice f')
                  , keepCall env f' (reducedArgKind xr : later) ->
            App f xr
          -- (the argument reduced above is the one the rules that reduce
          -- it look at: reduced once)
          Lam p body | not (isQuotedParam p), not (isLamExpr x) -> reduceLamArg d env p body x xr pureArg
          Lam _ _ -> let x' = case x of
                           Lam _ _ -> xr
                           _       -> x
                     in reduceApp d env f' x'
          _       -> reduceApp d env f' xr


reduceD d env (Lam p b)
  -- Quoted params: alpha-rename the real param name to prevent env capture.
  -- The body may contain $param (splice) which references the real name.
  | isQuotedParam p =
    let pn = lamParamName p
        allNames = Set.unions [ exprAllVars b, Map.keysSet (envMap env)
                              , envFVCache env ]
        fresh = freshName pn allNames
        b' = substExpr pn (Name fresh) b
        env' = envDelete fresh env
    in Lam ("#" <> fresh) (reduceD d env' b')
  -- Regular params: alpha-rename if the param could be captured
  | otherwise =
    -- (p free in a value in env: envFVCache holds the free variables of
    -- every value in env, so this needs no walk over the body's names)
    let needsRename = p `Map.member` envMap env || p `Set.member` envFVCache env
    in if needsRename
       then let allNames = Set.union (Map.keysSet (envMap env)) (exprAllVars b)
                fresh = freshName p allNames
                b' = substExpr p (Name fresh) b
                env' = envDelete fresh env
            in Lam fresh (reduceD d env' b')
       else let env' = envDelete p env
            in Lam p (reduceD d env' b)

-- A binder that clashes with a free variable of a value in env is renamed
-- first: otherwise a value substituted into the bindings or body (env maps
-- x to the outer r) would be captured by the inner binder r, and since
-- With bindings are recursive, r = f r would refer to itself.
reduceD d env (With body bindings)
  | not (Set.null clash) =
      let used = Set.unions [ envFVCache env, Map.keysSet (envMap env)
                            , exprAllVars (With body bindings) ]
          renames = snd (foldl (\(u, acc) n -> let f = freshName n u in (Set.insert f u, (n, f) : acc))
                               (used, []) (Set.toList clash))
          ren x = foldl (\acc (old, new) -> substExpr old (Name new) acc) x renames
          newName n = maybe n id (lookup n renames)
      in reduceD d env (With (ren body) [ b { bindName = newName (bindName b), bindBody = ren (bindBody b) } | b <- bindings ])
  where clash = Set.filter (`Set.member` envFVCache env) (Set.fromList (map bindName bindings))
reduceD d env (With body bindings) =
  let letNames = Set.fromList [bindName b | b <- bindings]
      envWithLet = env { envLetBound = Set.union letNames (envLetBound env), envDone = Map.empty }
      env' = evalBindings d envWithLet bindings
      body' = reduceD d env' body
      bs' = keptBindings d env' bindings
      keepBinding b = isResidual (bindBody b) || envIsImpure (bindName b) env'
      residualBs0 = filter keepBinding bs'
      -- (a binding whose value is known is dropped: not while what is left
      -- still refers to it by name)
      dropped0 = filter (not . keepBinding) bs'
      residualBs
        | null dropped0 = residualBs0
        | otherwise =
            let needs = Set.unions (exprFreeVars body' : map (exprFreeVars . bindBody) residualBs0)
                grow need dropped =
                  let (add, rest) = partition (\b -> bindName b `Set.member` need) dropped
                  in if null add then [] else
                       add ++ grow (Set.unions (need : map (exprFreeVars . bindBody) add)) rest
                restored = Set.fromList (map bindName (grow needs dropped0))
            in filter (\b -> keepBinding b || bindName b `Set.member` restored) bs'
      result = case body' of
        -- a block whose result is a binding that is an error, as in
        -- { _stmt = error "x"; _stmt }, is that error (so a top-level
        -- one is reported at compile time), when nothing else in it is
        -- left to run first (a print before it is still made)
        Name n | (Error m : _) <- [ bindBody b | b <- bs', bindName b == n ]
               , all (\b -> bindName b == n) residualBs -> Error m
        _ | null residualBs -> body'
          | otherwise -> pruneDeadWith (With body' residualBs)
      in result

-- Point (y = 2; x = 1) for a declared constructor: its fields in the
-- declared order, as Point 1 2 has them
reduceD d env (Record tag bindings)
  | not (T.null tag), Just declared <- ctorFields env tag
  , let given = map bindName bindings
  , given /= declared, length given == length declared, all (`elem` given) declared
  = Record tag [ reduceBind d env b | n <- declared, b <- bindings, bindName b == n ]
reduceD d env (Record tag bindings) =
  Record tag (map (reduceBind d env) bindings)

reduceD d env (FieldAccess e field) =
  let e' = forceThunk d env (reduceD d env e)
      -- selecting one field of a record literal drops the others: not when
      -- one of them has an effect ({a = c.f 1; b = 2}.b still calls c.f)
      othersEffect = case e' of
        Record _ bs -> any (\b -> bindName b /= field && hasEffect env (bindBody b)) bs
        _ -> False
      result = if othersEffect then FieldAccess e' field else reduceFieldAccess e' field
      -- (a function of a module reduced when it was loaded, with the
      -- bindings of it that it uses, is reduced already: reduced again
      -- here, reading one function redid most of its module)
      fromReduced = case e' of
        Namespace bs -> any isReducedMarker bs
        _ -> False
  in case result of
       With _ _ | not fromReduced -> reduceD d env result
       -- (an operator open to others' types names itself inside, as
       -- { (+) = ...; ... }: renamed there, as reducing it would, so the
       -- two are not one name to code generation)
       With v bs -> With v (map unshadowSelf bs)
       _        -> result

-- A module reduced when it was loaded (markReduced) is not reduced again
-- in each module importing it: a module refers only to its own bindings
-- (and the prelude's it keeps), so the importer's scope changes nothing
-- in it. (Reduced again, the work grew with the depth of the imports.)
-- (Its unions' constructors, which loading leaves out of the module's
-- bindings, are added as reducing it adds them; a module spreading
-- another, ... = import, is reduced again: its spread is made again.)
reduceD d env e@(Namespace bindings)
  | any isReducedMarker bindings, all ((/= "...") . bindName) bindings =
      let present = Set.fromList (map bindName bindings)
          withCtors b = b : [ reduceBind d env c | c <- drop 1 (expandUnion b)
                                                 , not (bindName c `Set.member` present) ]
          -- (a function hoistModules moved out of it is left here as its
          -- new name: the function that name is, as reducing it gives)
          alias b = case bindBody b of
            Name _ | null (bindParams b), bindDomain b `elem` [Value, Lazy] -> b { bindBody = reduceD d env (bindBody b) }
            _ -> b
      in Namespace (map alias (concatMap withCtors bindings))

reduceD d env (Namespace bindings) =
  let allBs = expandSpreads bindings
      expanded = concatMap expandUnion allBs
      (valueBs, annotBs) = partitionBindings expanded
      mergedValues = mergeOpenDefs valueBs
      letNames = Set.fromList [bindName b | b <- expanded]
      envWithLet = env { envLetBound = Set.union letNames (envLetBound env), envDone = Map.empty }
      env' = evalBindings d envWithLet expanded
      -- (as evalBindings reduced them, as a block's are: reducing each
      -- again doubled the work at every level of modules importing modules)
      valBs' = keptBindings d env' mergedValues
      annBs' = map (reduceBind d env') annotBs
      allOut = valBs' ++ annBs'
  in Namespace allOut

reduceD d env (Case scrut alts) =
  let scrut' = forceThunk d env (reduceD d env scrut)
  in if isResidual scrut'
     then case knownCase d env scrut' alts of
      Just r -> r
      Nothing -> case scrut of
       -- When the scrutinee is a name from env and ANY alt body references it,
       -- shadow the name with a fresh binding to prevent double evaluation.
       -- For non-let-bound names (e.g. lambda params bound to FFI calls),
       -- wrap in a With binding so the scrutinee is evaluated once at runtime.
       Name n
         | Map.member n (envMap env)
         , any (\(Alt _ g b) ->
             n `Set.member` exprFreeVars b
             || maybe False ((n `Set.member`) . exprFreeVars) g) alts ->
           let allNames = Set.unions
                 [ Map.keysSet (envMap env), exprAllVars scrut'
                 , Set.unions (concatMap (\(Alt _ g b) ->
                     exprAllVars b : maybe [] ((:[]) . exprAllVars) g) alts) ]
               fresh = freshName n allNames
               needsWrap = not (n `Set.member` envLetBound env)
               envShadow = envInsert n (Name fresh) (envDelete fresh env)
               envBase = if needsWrap
                         then envShadow { envLetBound = Set.insert fresh (envLetBound envShadow) }
                         else envShadow
               alts' = map (\alt@(Alt p g b) -> case p of
                 PWild | n `Set.member` exprFreeVars b
                         || maybe False ((n `Set.member`) . exprFreeVars) g ->
                   let envA = Set.foldl' (\e v -> envDelete v e) envBase (patVars (PVar fresh))
                   in Alt (PVar fresh) (fmap (reduceD d envA) g) (reduceD d envA b)
                 _ ->
                   -- For non-PWild patterns: when needsWrap, use envBase (fresh
                   -- will be bound by the With); otherwise use env (n is already
                   -- let-bound and safe to reference directly).
                   let envN = if needsWrap then envBase else env
                       envA = Set.foldl' (\e v -> envDelete v e) envN (patVars p)
                   in Alt p (fmap (reduceD d envA) g) (reduceD d envA b)) alts
           in if needsWrap
              then let binding = Binding { bindName = fresh, bindParams = []
                                         , bindBody = scrut'
                                         , bindDomain = Value, bindPos = Nothing }
                   in With (Case (Name fresh) alts') [binding]
              else Case scrut' alts'
       _ ->
         Case scrut' (map (\(Alt p g b) ->
            -- Alpha-rename pattern vars that collide with free vars in env
            -- values to prevent variable capture (e.g. fold callback capture).
            let pvs = patVars p
                envValFVs = envFVCache env
                captured = Set.intersection pvs envValFVs
            in if Set.null captured
               then let env' = Set.foldl' (\e v -> envDelete v e) env pvs
                    in Alt p (fmap (reduceD d env') g) (reduceD d env' b)
               else let allNames = Set.unions [ pvs, envValFVs, Map.keysSet (envMap env)
                                              , exprAllVars b
                                              , maybe Set.empty exprAllVars g ]
                        (p', sub) = Set.foldl' (\(pat, s) v ->
                          let fresh = freshName v (Set.unions [allNames, Set.fromList (map fst s)])
                          in (substPat v fresh pat, (v, Name fresh) : s)
                          ) (p, []) captured
                        applyS e = foldl (\e' (old, new) -> substExpr old new e') e sub
                        env' = Set.foldl' (\e v -> envDelete v e) env (patVars p')
                    in Alt p' (fmap (reduceD d env' . applyS) g) (reduceD d env' (applyS b))
            ) alts)
     else reduceCase d env scrut' alts

reduceD d env (Thunk body) =
  let body' = reduceD d env body
  in if isConcrete body' then body' else Thunk body'

reduceD d env (ListLit es) = listToCons (map (reduceD d env) es)

-- Import should have been resolved before reduction; if not, leave as-is
reduceD _ _ e@(Import _) = e

-- Quote: reify syntax as data (AST records), don't evaluate the body
reduceD _ _ (Quote e) = quoteExpr e

-- Splice: reduce the body; if it's an AST record, interpret as code and reduce.
-- If the body is still an unresolved Name, keep as residual Splice.
reduceD d env (Splice e) =
  let val = reduceD d env e
  in case val of
       Name _ -> Splice val  -- residual: name not yet resolved
       _ -> case spliceExprM val of
              Just expr -> reduceD d env expr
              -- (a call of a function making code, left as a call, such
              -- as a helper not inlined for its size: run, the code it
              -- makes spliced. Only such a call, and only when it makes
              -- quoted code: other code here is a splice's own, as if's
              -- branches are)
              Nothing | (Name _, _ : _) <- collectApp val
                      , Just v@(Record t _) <- evalConstCall d env val
                      , t `Set.member` quotedTags, Just expr <- spliceExprM v -> reduceD d env expr
                      | otherwise -> Splice val  -- can't splice non-AST value

-- CFunction is already fully concrete
reduceD _ _ e@(CFunction {}) = e

-- ── Binding evaluation (unified) ──────────────────────────────────

-- | Evaluate a sequence of bindings, extending the environment.
-- This is the unified dispatch: domain tag determines behavior.
evalBindings :: Int -> Env -> [Binding] -> Env
evalBindings d env bindings =
  let expanded = concatMap expandUnion bindings
      -- Separate by domain: value/lazy bindings go through SCC analysis,
      -- annotation bindings (type, trait, doc, parse) are processed immediately
      (valueBs, annotBs) = partitionBindings expanded
      -- Process annotations first (they inform value reduction)
      env1 = foldl (evalAnnotation d) env annotBs
      -- Merge open definitions for value bindings
      merged = mergeOpenDefs valueBs
      bindNames = Set.fromList [bindName b | b <- merged]
      -- SCC analysis for value bindings, over all of the block's names:
      -- local bindings that shadow builtins or outer names must still
      -- participate in cross-dependency tracking, otherwise SCC ordering
      -- may process dependents before the shadowing binding's CyclicSCC is
      -- installed.
      newOnlyNames = bindNames
      depsOf b =
        let name = bindName b
            -- (operators used infix count: x = f 1 with f using && must
            -- come after &&'s definition)
            -- (and constructor tags of record literals: `Cons {a = 1} t`
            -- needs Cons's definition to read the braces as its argument)
            e = wrapLambda (bindParams b) (bindBody b)
            refs = Set.unions [exprFreeVars e, exprOpNames e, exprRecordTags e]
            -- (and a builtin operator the bindings extend, used infix:
            -- ad u v = u + v comes after this level's (+), or its + is
            -- the primitive. Not for the operators' own definitions, which
            -- use each other's primitives: x + b.x in (+) is no cycle)
            opRefs = if name `elem` openOperators then Set.empty
                     else Set.intersection (Set.fromList openOperators) (allOpNames e)
            -- Self-references: always include (for self-recursion)
            selfRef = if name `Set.member` refs then Set.singleton name else Set.empty
            -- Cross-references: only to names NOT in parent scope or builtins
            crossRefs = Set.intersection newOnlyNames (Set.delete name (Set.union refs opRefs))
        in Set.toList (Set.union selfRef crossRefs)
      nodes = [ (b, bindName b, depsOf b) | b <- merged ]
      sccs = stronglyConnComp nodes
      -- (functions hoisted out of a module reduced when it was loaded:
      -- see hoistModules)
      reducedNames = Set.fromList [ bindName b | b <- bindings, isReducedMarker' b ]
      env2 = foldl (evalSCC d reducedNames) env1 { envPreReduced = Set.union reducedNames (envPreReduced env1) } sccs
      -- Type and trait checking integrated into the unified reducer
      -- Use original bindings (not expanded) for type checking to avoid
      -- expandUnion constructor bindings overriding detectUnion arity-0 types
      -- (an inlined copy of a function body was checked where the function
      -- is defined: checking every copy again repeats the work per call)
      -- (nor does a block the compiler made, or one of the prelude and the
      -- bundled std modules: no binding from the program's own files)
      fromProgram b = case bindPos b of
        Just pos -> not ("<" `isPrefixOf` srcFile pos)
        Nothing -> False
      unchecked = envInlined env || not (any fromProgram bindings)
      typeWarns  = if unchecked then [] else typeCheckBindings env2 bindings
      traitWarns = if unchecked then [] else capabilityWarnings env2 bindings
                     ++ parPurityWarnings env2 bindings
                     ++ worldFieldWarnings env2 bindings
      env3 = foldl (\e w -> envAddWarning w e) env2 (typeWarns ++ traitWarns)
  in env3

-- | par's two halves run at the same time, so neither may use the world:
-- a half that reaches it (world itself, or a name bound to a part of it)
-- is an error here. (A function given a capability as an argument is
-- caught when it runs: effects inside par stop the program.)
parPurityWarnings :: Env -> [Binding] -> [Warning]
parPurityWarnings env bindings =
  [ TraitWarning pos (bindName b)
      "par: both halves must be pure (this one uses world's effects)"
  | b <- bindings, bindDomain b `elem` [Value, Lazy]
  , let start = Set.insert "world" (envImpure env `Set.difference` Set.fromList (bindParams b))
  , pos <- nub (tainted (bindPos b) start (bindBody b)) ]
  where
    -- where par calls have a half that uses a world-derived name, with the
    -- world-derived names in scope (block bindings that use one are too)
    tainted pos ws e = case e of
      App (App (Name "par") a) c ->
        [ pos | any (uses ws) [a, c] ] ++ tainted pos ws a ++ tainted pos ws c
      Lam p body -> tainted pos (Set.insert "world" (Set.delete (lamParamName p) (Set.delete p ws))) body
      With body bs ->
        let ws' = foldl (\acc d -> if uses acc (bindBody d) then Set.insert (bindName d) acc
                                    else Set.delete (bindName d) acc) ws bs
        in concat [ tainted (maybe pos Just (bindPos d)) ws' (bindBody d) | d <- bs ]
           ++ tainted pos ws' body
      Quote _ -> []
      _ -> concatMap (tainted pos ws) (exprChildren e)
    -- (world.argv is a plain value, not an effect)
    uses ws h = case h of
      FieldAccess (Name "world") "argv" -> False
      Name n -> n `Set.member` ws
      Lam p body -> uses (Set.delete p ws) body
      Quote _ -> False
      _ -> any (uses ws) (exprChildren h)

-- | The :~ check (Core.Capabilities): run on a block of bindings with a
-- main or a :~ declaration, from main, following capabilities as values
capabilityWarnings :: Env -> [Binding] -> [Warning]
capabilityWarnings env bindings
  -- (the prelude's declarations, injected into every module, are the same
  -- each time: a block is checked for its own, or for main)
  | not (any (\b -> bindDomain b == Trait && not (isPreludePos (bindPos b))) bindings)
  , not (any (\b -> bindName b `elem` ["main", "_main"] && bindDomain b == Value) bindings) = []
  | otherwise =
      let tenv = collectTraitEnv env bindings
          cx = CapContext
            { ccCapabilities = worldCapabilities
            , ccGlobal = \n -> Map.lookup n (envMap env)
            , ccResolve = resolveEffects tenv }
      in [ TraitWarning pos name msg | CapIssue pos name msg <- capabilityIssues cx bindings ]

-- | main's world (and names bound to parts of it) asked for a field it
-- does not have: world.fs.read.remove is an error here, not when the line
-- runs (#21). Read from main as reduced: helpers given world are inlined,
-- and code that `compiles` or a known condition leaves out is gone. (Only
-- main's world: a function's parameter named world may be given another
-- record.)
worldFieldWarnings :: Env -> [Binding] -> [Warning]
worldFieldWarnings env bindings =
  [ TraitWarning pos "main" msg
  | b <- bindings, bindName b == "main", bindDomain b == Value, not (null (bindParams b))
  , Just reduced <- [Map.lookup "main" (envMap env)]
  , Lam w body <- [stripWith reduced]
  , (pos, msg) <- nub (go (bindPos b) (Map.singleton (lamParamName w) []) body) ]
  where
    stripWith (With e _) = stripWith e
    stripWith e = e
    leaves = Set.fromList (map fst worldCapabilities)
    records = Set.fromList [ take k path | (path, _) <- worldCapabilities, k <- [0 .. length path - 1] ]
    fieldsOf path = nub [ p !! length path | (p, _) <- worldCapabilities, take (length path) p == path, length p > length path ]
    -- (the world path an expression names, if it is a chain from one)
    pathOf ws e = case e of
      Name n -> Map.lookup n ws
      FieldAccess x f -> (++ [f]) <$> pathOf ws x
      _ -> Nothing
    check pos ws e = case pathOf ws e of
      Just path | not (null path), let parent = init path
                , parent `Set.member` records, not (path `Set.member` records), not (path `Set.member` leaves) ->
          [ (pos, "world" <> T.concat (map ("." <>) parent) <> " has no " <> last path
                  <> " (it has " <> T.intercalate ", " (fieldsOf parent) <> ")") ]
      _ -> []
    go pos ws e = case e of
      FieldAccess x _ -> case check pos ws e of
        [] -> go pos ws x
        errs -> errs
      Lam p body -> go pos (Map.delete (lamParamName p) (Map.delete p ws)) body
      With body bs ->
        let ws' = foldl (\acc d -> case (bindParams d, pathOf acc (bindBody d)) of
                           ([], Just path) -> Map.insert (bindName d) path acc
                           _ -> Map.delete (bindName d) acc) ws bs
        in concat [ go (maybe pos Just (bindPos d)) (foldr Map.delete ws' (bindParams d)) (bindBody d) | d <- bs ]
           ++ go pos ws' body
      Case sc alts -> go pos ws sc ++ concat [ maybe [] (go pos ws') g ++ go pos ws' a
                                             | Alt pat g a <- alts, let ws' = foldr Map.delete ws (Set.toList (patVars pat)) ]
      Quote _ -> []
      _ -> concatMap (go pos ws) (exprChildren e)

-- | Partition bindings into value/lazy vs annotation domains
partitionBindings :: [Binding] -> ([Binding], [Binding])
partitionBindings = foldr go ([], [])
  where
    go b (vs, as) = case bindDomain b of
      Value -> (b:vs, as)
      Lazy  -> (b:vs, as)
      _     -> (vs, b:as)

-- | Process an annotation binding within the unified reducer.
-- Type/Trait annotations get reduced and stored in their respective env maps.
-- NOTE: Type annotations are NOT reduced through the normal reducer because
-- the `:` operator means function arrow in the type domain, not cons.
evalAnnotation :: Int -> Env -> Binding -> Env
evalAnnotation d env b = case bindDomain b of
  Type  -> envInsertType (bindName b) (bindBody b) env  -- store raw
  Trait -> let tr = reduceD d env (bindBody b)
           in envInsertTrait (bindName b) tr env
  Doc   -> env  -- docs are informational; no effect on reduction
  Parse -> env  -- parse config handled pre-parse; no effect on reduction
  _     -> env  -- shouldn't happen

-- | Evaluate one SCC group of value bindings
isNamespaceVal :: Expr -> Bool
isNamespaceVal (Namespace _) = True
isNamespaceVal _ = False

evalSCC :: Int -> Set.Set Text -> Env -> SCC Binding -> Env
evalSCC d reducedNames env (AcyclicSCC b) =
  let name = bindName b
      b' = case Map.lookup name (envMap env) of
             Just oldExpr ->
               let newBody = wrapLambda (bindParams b) (bindBody b)
               in case chainOpen newBody oldExpr of
                    Just merged -> b { bindBody = merged, bindParams = [] }
                    Nothing     -> b
             -- (an extension of a builtin operator extends the primitive)
             Nothing | name `elem` openOperators ->
               case chainOpen (wrapLambda (bindParams b) (bindBody b)) (primOperator name) of
                 Just merged -> b { bindBody = merged, bindParams = [] }
                 Nothing     -> b
             Nothing -> b
      body = selfCalls (wrapLambda (bindParams b') (bindBody b'))
      -- (a definition of a builtin operator calls itself where its body
      -- uses the operator: it is recursive, as a function is)
      selfCalls e | name `elem` openOperators = operatorCalls name (numbersFallThrough name e) e
                  | otherwise = e
      val = if bindDomain b' == Lazy
            then bindBody b'
            -- (a function hoisted out of a module reduced when it was
            -- loaded is that reduction: reducing it again, once more for
            -- the program, cost more than the module's own reduction)
            -- (a module moved out of one is reduced as one: see Namespace)
            else if name `Set.member` reducedNames && b' == b && not (name `elem` openOperators)
                    && not (isNamespaceVal body)
              then body
              else timedBinding (T.null (envOwner env)) name (reduceD d (owned name env) body)
      -- (what the block keeps of it: the same reduction, when the body is
      -- the binding's own, not merged with an open definition; and when
      -- it was reduced, so the block knows what came before it)
      done e = e { envDone = Map.insert name (Map.size (envDone e), kept) (envDone e) }
      kept | bindDomain b == Value, b' == b, name `notElem` openOperators = Just val
           | otherwise = Nothing
      -- Bindings annotated :~ [pure] are never marked impure — the user asserts
      -- the call chain is side-effect-free, and the trait checker validates that
      -- independently.  For all other bindings, mark impure if world-tainted OR
      -- if the reduced value is a C FFI call.
      env1 = if isPureTrait name env
             then env
             else if tainted || isCFunctionCall val || mayCallEffect env val
                  then envMarkImpure name env else env
      -- (a function is tainted by what its reduced code names: one read
      -- from a record that also holds effectful functions, as an operator
      -- destructured from a module is, is not tainted by them)
      tainted | isLamValue val = isWorldTainted env val
              | otherwise = isWorldTainted env body
      -- Emit warnings for Error nodes in reduced value
      env2 = case val of
        Error msg -> envAddWarning (GeneralWarning (bindPos b) (name <> ": " <> msg)) env1
        _         -> foldl (\e m -> envAddWarning (GeneralWarning (bindPos b) (name <> ": " <> m)) e)
                           env1 (nub (missingFieldErrors val))
      -- When a binding is a Name alias pointing to an envRec name,
      -- propagate envRec status so the alias is also treated as recursive.
      -- This prevents the App handler from inlining the recursive body
      -- when the alias name is used (e.g. shadow-renamed builtins).
      -- (only for functions: a constructor's binding, True = True (), counts
      -- as recursive by its tag, and an alias of it, as in a block's last
      -- statement, is just the value)
      env3 = case body of
        Name m | Set.member m (envRec env2), isFunctionValue val -> env2 { envRec = Set.insert name (envRec env2) }
        _      -> env2
      isFunctionValue v = case v of
        Lam _ _ -> True
        With (Lam _ _) _ -> True
        Name _ -> True
        _ -> False
      -- (a definition of a builtin operator is recursive: a call of it
      -- whose operands are not known stays a call, and is not inlined)
      env4 | isJust (operatorOf name), isFunctionValue val = env3 { envRec = Set.insert name (envRec env3) }
           | otherwise = env3
  in case val of
       Error _ -> done env4  -- don't insert error nodes (type mismatches, etc.)
       _       -> envInsert name val (done env4)

evalSCC _ _ env (CyclicSCC bs) =
  let recNames = Set.fromList (map bindName bs)
      env1 = env { envRec = Set.union recNames (envRec env) }
      env2 = foldl (\e b ->
               let body = wrapLambda (bindParams b) (bindBody b)
               in envInsert (bindName b) body e
             ) env1 bs
      -- A member that runs an effect (a C call, world, or a call of an
      -- effectful function, including another member) is effectful; found
      -- by fixpoint, since members call each other
      markEffects e =
        let new = [ bindName b | b <- bs, not (envIsImpure (bindName b) e)
                  , not (isPureTrait (bindName b) e)
                  , let body = wrapLambda (bindParams b) (bindBody b)
                  , isWorldTainted e body || mayCallEffect e body ]
        in if null new then e else markEffects (foldr envMarkImpure e new)
  in markEffects env2

-- ── Reduce a binding's body ──────────────────────────────────────

-- | A binding of a block (or the top level) as it is kept: its value as
-- evalBindings reduced it (envDone), or reduced here. Only for a name
-- bound once among bs (one bound twice has two values), reduced after
-- each of them it names: evalBindings's order does not wait for a name
-- the enclosing scope has too ((*) defined in a block, used before it),
-- and that use is reduced again here, with the block's.
keptBindings :: Int -> Env -> [Binding] -> [Binding]
keptBindings d env bs = map (keptBinding d env once) bs
  where once = Map.keysSet (Map.filter (== (1 :: Int)) (Map.fromListWith (+) [(bindName b, 1) | b <- bs]))

keptBinding :: Int -> Env -> Set.Set Text -> Binding -> Binding
keptBinding d env once b
  -- (a function hoisted out of a module reduced when it was loaded, a
  -- recursive one too, or one using one, which envDone does not have)
  | bindDomain b == Value, bindName b `Set.member` envPreReduced env
  , not (isNamespaceVal (bindBody b)), bindName b `notElem` openOperators
  , bindName b `Set.member` once =
      b { bindBody = wrapLambda (bindParams b) (bindBody b), bindParams = [] }
  | bindDomain b == Value
  , bindName b `Set.member` once
  , Just (i, Just v) <- Map.lookup (bindName b) done
  , all (before i) (Set.toList (Set.intersection once refs)) = b { bindBody = v, bindParams = [] }
  | otherwise = reduceBind d env b
  where
    done = envDone env
    e = wrapLambda (bindParams b) (bindBody b)
    -- (every operator it uses: a builtin one too, which a block may extend)
    refs = Set.delete (bindName b) (Set.unions [exprFreeVars e, allOps e, exprRecordTags e])
    allOps ex = case ex of
      BinOp op l r -> Set.insert op (Set.union (allOps l) (allOps r))
      _ -> Set.unions (map allOps (exprChildren ex))
    before i n = maybe False (\(j, _) -> j < i) (Map.lookup n done)

reduceBind :: Int -> Env -> Binding -> Binding
reduceBind d env0 b =
  let env = owned (bindName b) env0 in
  case bindDomain b of
    Value -> b { bindBody = reduceD d env (wrapLambda (bindParams b) (bindBody b)), bindParams = [] }
    Lazy  -> b { bindBody = reduceD d env (bindBody b) }
    Type  -> b
    Trait -> b { bindBody = reduceD d env (bindBody b) }
    Doc   -> b
    Parse -> b

-- ── Application reduction ─────────────────────────────────────────

reduceApp :: Int -> Env -> Expr -> Expr -> Expr
-- _opOr op f a b (see opOr): the primitive for known numbers, the call of f
-- for a known non-number, otherwise left to run time
reduceApp d env f x
  | (Builtin "_opOr", [StringLit op, g, l, r]) <- collectApp (App f x) =
      let known e = isConcrete e
          isNum e = case e of
            IntLit _ -> True
            FloatLit _ -> True
            _ -> False
      in if isNum l && isNum r then reduceBinOp op l r
         else if (known l && not (isNum l)) || (known r && not (isNum r))
           then reduceD d env (App (App g l) r)
           else App (App (App (App (Builtin "_opOr") (StringLit op)) g) l) r
-- A primitive operator (an extended operator's fallback): computed when
-- the operands are known, otherwise left as the primitive's call
reduceApp _ _ (App (Builtin op) l) r
  | op `elem` openOperators = case reduceBinOp op l r of
      BinOp _ l' r' -> App (App (Builtin op) l') r'
      v -> v
-- (and given one operand, still the primitive: not the operator the name
-- means here, which a program may extend)
reduceApp _ _ (Builtin op) l
  | op `elem` openOperators = App (Builtin op) l
-- A saturated call of a Builtin node (a builtin as a prelude or module
-- function's body has it) on known values: computed, whatever the names
-- in scope here are (the name may not mean the builtin where it was
-- inlined: slice in startsWith, inlined into a module with its own)
reduceApp _ _ f x
  | (Builtin n, args) <- collectApp (App f x), Just r <- foldPrim n args = r
-- Builtin normalization: convert Builtin to Name for pattern dispatch.
-- If the result is residual (App), restore Builtin markers so codegen
-- knows this is a builtin, not a user-defined name.
reduceApp d env f x
  | Just f' <- normBuiltinApp f =
    let result = reduceApp d env f' x
    in case result of
         App _ _ -> App f x   -- residual: keep original Builtin markers
         _       -> result    -- concrete: use reduced result
  where
    normBuiltinApp (Builtin n) = Just (Name n)
    normBuiltinApp (App inner y) = case normBuiltinApp inner of
      Just inner' -> Just (App inner' y)
      Nothing     -> Nothing
    normBuiltinApp _ = Nothing
-- Quoted parameter: auto-quote the argument (don't evaluate it).
-- Quoted params don't consume depth since they don't evaluate their
-- argument — they exist for control flow (if, &&, ||) and are safe.
reduceApp d env (Lam p body) arg
  | isQuotedParam p =
    let realName = lamParamName p
        argFV = exprFreeVars arg
        bodyFV = exprFreeVars body
        bodyUsesParam = realName `Set.member` bodyFV
    in if realName `Set.member` argFV
       then -- Alpha-rename to avoid capture
         let allNames = Set.unions [argFV, exprAllVars body, Map.keysSet (envMap env)]
             fresh = freshName realName allNames
             body' = substExpr realName (Name fresh) body
             quoted = quoteExpr arg
             env' = (envInsert fresh quoted env) { envLetBound = Set.delete fresh (envLetBound env) }
         in reduceD d env' body'
       else let quoted = quoteExpr arg
                env' = (envInsert realName quoted env) { envLetBound = Set.delete realName (envLetBound env) }
            in reduceD d env' body
-- Shared argument: a residual computation passed to a parameter used more
-- than once is bound once instead of substituted at every use. Runtime calls
-- are strict, so this is the program's own evaluation order, and it keeps
-- inlining chains (str_reverse -> map -> fold ...) from copying the same
-- expression into every use site at each level.
reduceApp d env (Lam p body) arg
  | not (isQuotedParam p) = reduceLamArg d env p body arg (pruneDeadWith (reduceD (d - 1) env arg)) False

-- Sized type constructors: Int' N val, UInt' N val, Float' N val
-- Int'/UInt'/Float' are uppercase names, so they auto-construct as records.
-- After first arg (width), we get Record "Int'" [_0=width].
-- On second arg (value), we intercept and produce SizedInt/SizedFloat.
-- When val is a literal, we clamp at compile time.
-- When val is a residual, we emit a runtime clamp call.
reduceApp _ _ (Record "Int'" [b]) val
  | Just w <- intVal (bindBody b), Just n <- intVal val = sizedLit (fromInteger w) True n
  | Just w <- intVal (bindBody b) =
      App (App (Name "__sized_int") (IntLit w)) val
reduceApp _ _ (Record "UInt'" [b]) val
  | Just w <- intVal (bindBody b), Just n <- intVal val = sizedLit (fromInteger w) False n
  | Just w <- intVal (bindBody b) =
      App (App (Name "__sized_uint") (IntLit w)) val
reduceApp _ _ (Record "Float'" [b]) val
  | Just w <- intVal (bindBody b), Just d <- floatVal val = SizedFloat d (fromInteger w)
  | Just w <- intVal (bindBody b), Just n <- intVal val   = SizedFloat (fromInteger n) (fromInteger w)
  | Just _ <- intVal (bindBody b) = val  -- Float coercion is a no-op at runtime
reduceApp _ _ (Record tag fields) arg =
  -- Auto-constructor application: extend record with positional field
  let idx = length fields
      fieldName = "_" <> T.pack (show idx)
      newField = Binding { bindName = fieldName, bindParams = []
                         , bindBody = arg, bindDomain = Value, bindPos = Nothing }
  in Record tag (fields ++ [newField])
-- A saturated builtin call on known values: computed with Core.Prim, the
-- interpreter's own definitions.
reduceApp _ env f x
  | (Name n, args) <- collectApp (App f x), isBuiltinRef env n, Just r <- foldPrim (stripShadowPrefix n) args = r
-- Builtin: tag extracts the tag name from a record
reduceApp _ _ (Name "tag") (Record t _) = StringLit t
-- Builtin: fields returns list of field values
reduceApp _ _ (Name "fields") (Record _ bs) =
  listToCons [bindBody b | b <- bs]
-- Builtin: fieldNames returns list of field name strings
reduceApp _ _ (Name "fieldNames") (Record _ bs) =
  listToCons [StringLit (bindName b) | b <- bs]
-- Builtin: getField rec name — curried: (getField rec) returns a closure, applied to name does lookup
reduceApp d env (App (Name "getField") rec) (StringLit name) =
  case reduceD d env rec of
    Record _ bs -> case [bindBody b | b <- bs, bindName b == name] of
      (v:_) -> Record "Just" [Binding { bindName = "val", bindParams = []
                                      , bindBody = v, bindDomain = Value, bindPos = Nothing }]
      []    -> Record "Nothing" []
    r -> App (App (Name "getField") r) (StringLit name)
-- Builtin: setField rec name val — curried
reduceApp d env (App (App (Name "setField") rec) (StringLit name)) val =
  case reduceD d env rec of
    Record tag bs ->
      let updated = [if bindName b == name then b { bindBody = val } else b | b <- bs]
          found = any (\b -> bindName b == name) bs
          bs' = if found then updated
                else bs ++ [Binding { bindName = name, bindParams = []
                                    , bindBody = val, bindDomain = Value, bindPos = Nothing }]
      in Record tag bs'
    r -> App (App (App (Name "setField") r) (StringLit name)) val
-- Builtin: join delim list
reduceApp _ _ (App (Name jn) (StringLit delim)) lst
  | jn == "join" || jn == "_joinStr"
  , Just strs <- consToStrings lst = StringLit (T.intercalate delim strs)
  where
    consToStrings (Record "Nil" _) = Just []
    consToStrings (Record "Cons" [hd, tl])
      | StringLit s <- bindBody hd = (s :) <$> consToStrings (bindBody tl)
    consToStrings _ = Nothing
-- Builtin: __ffi_apply annotateExpr namespace
-- Injects the backend-specific ffi object as first arg to the annotate function,
-- applies it to the namespace, processes descriptors, and returns a modified namespace.
reduceApp d env (App (Name "__ffi_apply") annotateExpr) ns@(Namespace _) =
  let ffiObj = reduceD d env ffiNamespace
      -- (a function with the definitions it uses around it, as options
      -- computed at compile time give one, is applied as reduceD applies it)
      descriptors = case annotateExpr of
        With _ _ -> reduceD d env (App (App annotateExpr ffiObj) ns)
        _ -> reduceApp d env (reduceApp d env annotateExpr ffiObj) ns
  in ffiApply descriptors ns
reduceApp _ _ f x = App f x

-- | reflect's result for a reduced value (see reduceD): the function as
-- quoted code, with a record of its free names' values (env) and the
-- quoted definitions of the functions it calls by name (defs). The
-- function is reduced again with every helper it calls inlined, large
-- ones too (a call left for its size elsewhere): code given to a GPU or
-- another language can only call what it has.
reflectFn :: Int -> Env -> Expr -> Expr
-- (a module's function read from outside is the function with the module's
-- bindings it uses: reflected among them, so the names in its env are
-- theirs, not the caller's)
-- (The reflection names what it uses in env, as code; the module's other
-- bindings, which its quoted code mentions only as data, are not kept
-- around it: they would hide that it is a known value.)
reflectFn d env0 (With body bs) = case reduceD d env0 (With (App (Builtin "_reflectKeeping") body) bs) of
  With r@(Record "Reflected" _) bs' ->
    let names = Set.fromList (map bindName bs')
        need = closureNsDeps bs' (Set.intersection names (exprFreeVars r)) names
        kept = [ b | b <- bs', bindName b `Set.member` need ]
    in if null kept then r else With r kept
  r -> r
reflectFn d env0 v = case known v of
  Just fn0 ->
    let -- (an operator a module extends, bound around what the function
        -- called of the module's, stays the operator in the code, its
        -- definition in defs: as in the module's own functions)
        (fn, opDefs) = hoistOperators fn0
        (defs, rt0) = walk (Set.fromList (map fst opDefs)) (reverse opDefs) []
                        (Set.toList (Set.unions (exprFreeVars fn : map (exprFreeVars . snd) opDefs)))
        -- (and the constructors of the records the code makes, which
        -- partial evaluation made literals: Dot, not a name)
        made = [ t | t <- Set.toList (Set.unions (map recordTags (fn : map snd defs)))
                   , t `notElem` rt0, isCtor t ]
        rt = made ++ rt0
    in Record "Reflected"
         [ mkBind "code" (quoteExpr fn)
         , mkBind "env" (Record "" [mkBind n (Name n) | n <- reverse rt])
         , mkBind "defs" (Record "" [mkBind n (quoteExpr e) | (n, e) <- reverse defs]) ]
  -- (a name not known yet, as a parameter is, may be once its function
  -- is inlined: the call stays until then)
  Nothing | Name _ <- v -> App (Builtin "reflect") v
          -- (and what is computed from one, st.arr.at of a parameter st)
          | any unknownName (Set.toList (exprFreeVars v)) -> App (Builtin "reflect") v
          | otherwise -> Error "reflect needs a function known at compile time (a function defined by name, as at the top level, not a value computed at run time)"
  where
    env = env0 { envReflect = True }
    -- (a parameter, or a name bound to what is not known yet: _arrOf e of
    -- one, not a value or a function)
    unknownName n = case envLookup n env0 of
      Just (Name m) -> m == n
      Nothing -> not (isBuiltinRef env0 n || Set.member n builtinNames)
      Just e -> not (isConcrete e || isLamValue e)
    -- (a name of a known function, as a recursive one stays, is that function)
    known e = case e of
      Lam _ _ -> Just (reduceD d env e)
      Name n | Just l@(Lam _ _) <- envLookup n env -> Just (reduceD d env l)
      -- (a known function given some of its arguments, as a call left
      -- for its size is: the function of the rest)
      App _ _ | (Name n, args) <- collectApp e, Just l@(Lam _ _) <- envLookup n env
              , lamArity l > length args ->
          case applyArgs (Set.unions (map exprFreeVars args)) l args of
            r@(Lam _ _) -> Just (reduceD d env r)
            _ -> Nothing
      _ -> Nothing
    lamArity (Lam _ b) = 1 + lamArity b
    lamArity _ = 0 :: Int
    -- (each argument bound by name, as a With: not copied into the body;
    -- the remaining parameters renamed apart from the arguments' names)
    applyArgs fvs l args = bindArgs (unclash fvs l) args
    bindArgs l [] = l
    bindArgs (Lam p b) (a : as) =
      let q = lamParamName p
      in case bindArgs b as of
           Lam p' b' -> Lam p' (With b' [mkBind q a])
           other -> With other [mkBind q a]
    bindArgs l _ = l
    unclash fvs (Lam p b)
      | lamParamName p `Set.member` fvs, not (isQuotedParam p) =
          let fresh = freshName p (Set.unions [fvs, exprAllVars b])
          in Lam fresh (unclash fvs (substExpr p (Name fresh) b))
      | otherwise = Lam p (unclash fvs b)
    unclash _ e = e
    walk _ defs rt [] = (defs, rt)
    walk seen defs rt (n : ns)
      | Set.member n seen = walk seen defs rt ns
      | otherwise =
          let seen' = Set.insert n seen
              -- (a constructor is in env too, as itself: code given the
              -- reflection can make the records the code does)
              ctorRt = if isCtor n then n : rt else rt
          in case classify n of
               Just (Left l) -> walk seen' ((n, l) : defs) ctorRt (ns ++ Set.toList (exprFreeVars l))
               Just (Right ()) -> walk seen' defs (n : rt) ns
               Nothing -> walk seen' defs ctorRt ns
    -- a known function (Left), a value only known at run time (Right), or
    -- a builtin or constructor, left as its name (Nothing)
    classify n
      | isBuiltinRef env n || Set.member n builtinNames = Nothing
      -- (a function marked runtime, the code calling it by name, as a
      -- builtin: not in env, whose values are then known at compile time)
      | Just v <- envLookup n env, runtimeFn (8 :: Int) v = Nothing
      | otherwise = case envLookup n env of
          Just l@(Lam _ _) -> Just (Left (reduceD d env l))
          -- (a module's function, with the module's bindings it uses: an
          -- operator a module extends, imported)
          Just w@(With body _) | isLamValue body -> Just (Left (reduceD d env w))
          Just (Builtin _) -> Nothing
          -- (a constructor's value, Nothing or True, is itself; another
          -- record the code reads, made of values known only at run time
          -- or not, is in env)
          Just (Record t []) | not (T.null t) -> Nothing
          _ -> Just (Right ())
    -- (runtime f, f a function: through names for it, blocks around it and
    -- a module's field, normalize = gpu.mgGpu_normalize)
    runtimeFn k v = k > 0 && case v of
      App (Builtin "runtime") f -> isLamValue f
      With b _ -> runtimeFn (k - 1) b
      Name m -> maybe False (runtimeFn (k - 1)) (envLookup m env)
      FieldAccess (Name m) f -> case envLookup m env of
        Just (Namespace bs) -> maybe False (runtimeFn (k - 1)) (lookup f [ (bindName b, bindBody b) | b <- bs ])
        Just (Record _ bs) -> maybe False (runtimeFn (k - 1)) (lookup f [ (bindName b, bindBody b) | b <- bs ])
        _ -> False
      _ -> False
    -- (a constructor's definition makes a record tagged with its name, or
    -- with the end of it: a module's hoisted copy is _S<n>_M_V)
    isCtor n = case envLookup n env of
      Just v | Record t _ <- stripLams v, not (T.null t) -> n == t || ("_" <> t) `T.isSuffixOf` n
      _ -> False
    stripLams (Lam _ b) = stripLams b
    stripLams e = e
    recordTags e = case e of
      Record t bs | not (T.null t) -> Set.insert t (Set.unions (map (recordTags . bindBody) bs))
      _ -> Set.unions (map recordTags (exprChildren e))

-- | reflect (no options) or reflectWith (its options, as a value), for
-- the interpreter running code at compile time
reflectHere :: Int -> Env -> Maybe Value -> Expr -> Expr
reflectHere d env mo code = case mo of
  Nothing -> reflectFn d env { envKeep = KeepNone } code
  Just o -> case valueToCode o of
    Just opts -> reflectWithFn d env opts code
    Nothing -> Error "reflectWith: its options must be known at compile time"

-- | Whether g names reflectWith (the builtin, not a binding of the name)
isReflectWithRef :: Env -> Expr -> Bool
isReflectWithRef env g = case g of
  Name n -> stripShadowPrefix n == "reflectWith" && (isBuiltinRef env n || envLookup n env == Nothing)
  Builtin "reflectWith" -> True
  _ -> False

-- | reflectWith's result: f reflected with every named helper kept as a
-- call, to count how often each is called; then each that is not
-- recursive given to the policy (inline) once; then f reflected again,
-- keeping those it said not to inline. Options with no inline: reflect.
reflectWithFn :: Int -> Env -> Expr -> Expr -> Expr
reflectWithFn d env opts v = case opts of
  Record "" bs
    | (b : _) <- [ b | b <- bs, bindName b `notElem` ["inline"] ] ->
        Error ("reflectWith: no option " <> bindName b <> " (it has inline)")
    | Just pol <- lookup "inline" [ (bindName b, bindBody b) | b <- bs ] ->
        let first = reflectAs KeepAll
        in case reflectedParts first of
             Nothing -> residual first
             Just (code, defs) -> case mapM (decide pol) (helperSummaries code defs) of
               Left err -> Error err
               Right verdicts -> residual (reflectAs (KeepOnly (Set.fromList [ n | (n, False) <- verdicts ])))
    | otherwise -> residual (reflectAs KeepNone)
  _ | isConcrete opts -> Error "reflectWith: its options are a record, as (inline = \\h -> 1)"
    | otherwise -> App (App (Builtin "reflectWith") opts) v
  where
    reflectAs k = reflectFn d env { envKeep = k } v
    -- (a function not known yet: the call stays, as reflect's does)
    residual r = case r of
      App (Builtin "reflect") v' -> App (App (Builtin "reflectWith") opts) v'
      With r' rbs -> With (residual r') rbs
      _ -> r
    -- (what the reducer does not fold, the interpreter runs)
    decide pol (n, summary) =
      let call = App pol summary
          r = case reduceD d env call of
                v | isConcrete v -> v
                v -> fromMaybe v (evalConstCall d env call)
      in case r of
           IntLit 0 -> Right (n, False)
           IntLit _ -> Right (n, True)
           Record "False" [] -> Right (n, False)
           Record "True" [] -> Right (n, True)
           Error m -> Left m
           _ -> Left ("reflectWith: inline must give 1 or 0 at compile time, for " <> helperDisplayName n)

-- | A reflection's code and defs, unquoted (Nothing: not a reflection, as
-- reflect left for a function known later)
reflectedParts :: Expr -> Maybe (Expr, [(Text, Expr)])
reflectedParts r = case r of
  With r' _ -> reflectedParts r'
  Record "Reflected" bs -> do
    code <- spliceExprM =<< field "code" bs
    Record _ ds <- field "defs" bs
    defs <- mapM (\b -> (,) (bindName b) <$> spliceExprM (bindBody b)) ds
    pure (code, defs)
  _ -> Nothing
  where field k bs = lookup k [ (bindName b, bindBody b) | b <- bs ]

-- | A helper's name as written: a module's hoisted copy is _S<n>_M_name
helperDisplayName :: Text -> Text
helperDisplayName n
  | Just rest <- T.stripPrefix "_S" n
  , (digits, after) <- T.span isDigit rest
  , not (T.null digits)
  , Just name <- T.stripPrefix "_M_" after
  = name
  | otherwise = stripShadowPrefix n

-- | What reflectWith's policy is told of each helper in defs that is not
-- recursive: (name = as written; def = its name in defs; size = the
-- nodes of its code; calls = its calls were every helper inlined: those
-- in the code, and in each helper by as often as that one is called).
-- (A function the code binds itself is counted through as a helper is.)
helperSummaries :: Expr -> [(Text, Expr)] -> [(Text, Expr)]
helperSummaries code defs =
  [ (n, Record "" [ mkBind "name" (StringLit (helperDisplayName n))
                  , mkBind "def" (StringLit n)
                  , mkBind "size" (IntLit (fromIntegral (exprSize body)))
                  , mkBind "calls" (IntLit (fromIntegral (Map.findWithDefault 0 n calls))) ])
  | (n, body) <- defs, not (Set.member n recursive) ]
  where
    locals = concatMap localFns (code : map snd defs)
    nodes = defs ++ [ l | l@(n, _) <- locals, n `notElem` map fst defs ]
    targets = Set.fromList (map fst nodes)
    sitesOf = Map.fromList [ (n, siteCounts targets body) | (n, body) <- nodes ]
    rootSites = siteCounts targets code
    sccs = stronglyConnComp [ (n, n, Map.keys (Map.findWithDefault Map.empty n sitesOf)) | (n, _) <- nodes ]
    recursive = Set.fromList (concat [ ns | CyclicSCC ns <- sccs ])
    sccId = Map.fromList [ (n, i) | (i, c) <- zip [0 :: Int ..] sccs, n <- flattenSCC' c ]
    flattenSCC' c = case c of
      AcyclicSCC n -> [n]
      CyclicSCC ns -> ns
    -- (callers first: stronglyConnComp gives the called before callers)
    calls = foldl' addScc Map.empty (reverse sccs)
    addScc acc c = foldl' (\m n -> Map.insert n (callsOf m n) m) acc (flattenSCC' c)
    callsOf m b = Map.findWithDefault 0 b rootSites
      + sum [ k * Map.findWithDefault 0 a m
            | (a, sa) <- Map.toList sitesOf, Map.lookup a sccId /= Map.lookup b sccId
            , Just k <- [Map.lookup b sa] ]

-- | How often each of the names is used in code (not under a binder of
-- the name, nor within a function a block binds: a helper of its own)
siteCounts :: Set.Set Text -> Expr -> Map.Map Text Int
siteCounts targets0 = go targets0 Map.empty
  where
    go ts acc e = case e of
      Name n | Set.member n ts -> Map.insertWith (+) n 1 acc
      Lam p b -> go (Set.delete (lamParamName p) ts) acc b
      With b bs ->
        let ts' = ts `Set.difference` Set.fromList [ bindName x | x <- bs, not (isLamValue (bindBody x)) ]
            acc' = foldl' (go ts') acc [ bindBody x | x <- bs, not (isLamValue (bindBody x)) ]
        in go ts' acc' b
      Quote _ -> acc
      _ -> foldl' (go ts) acc (exprChildren e)

-- | The functions code's blocks bind, anywhere in it
localFns :: Expr -> [(Text, Expr)]
localFns e = case e of
  With b bs -> [ (bindName x, bindBody x) | x <- bs, isLamValue (bindBody x) ]
               ++ concatMap localFns (b : map bindBody bs)
  Quote _ -> []
  _ -> concatMap localFns (exprChildren e)

-- | The definitions of builtin operators (+, ==, ...) bound in an
-- expression's blocks, each with the block's bindings it uses, taken out
-- of the expression: what reflect gives as defs, the operator staying its
-- name in the code. (The first of a name; quoted code is left as it is.)
hoistOperators :: Expr -> (Expr, [(Text, Expr)])
hoistOperators e0 = (strip e0, nubBy (\a b -> fst a == fst b) (collect e0))
  where
    isOp b = isJust (operatorOf (bindName b)) && bindDomain b `elem` [Value, Lazy]
             && isLamValue (bindBody b)
    base n = fromMaybe n (operatorOf n)
    collect e = case e of
      Quote _ -> []
      With body bs ->
        let names = Set.fromList (map bindName bs)
            withDeps x =
              let need = closureNsDeps bs (Set.intersection names (exprFreeVars x)) names
                  ks = [ b | b <- bs, bindName b `Set.member` need, not (isOp b) ]
              in if null ks then x else With x ks
        in [ (base (bindName b), withDeps (bindBody b)) | b <- bs, isOp b ]
           ++ concatMap collect (body : map bindBody bs)
      _ -> concatMap collect (exprChildren e)
    strip e = case e of
      Quote _ -> e
      With body bs | any isOp bs ->
        let -- (a copy renamed apart is the operator again)
            unrename x = foldl (\acc b -> if bindName b == base (bindName b) then acc
                                           else substExpr (bindName b) (Name (base (bindName b))) acc)
                               x (filter isOp bs)
            body' = strip (unrename body)
            rest = [ b { bindBody = strip (unrename (bindBody b)) } | b <- bs, not (isOp b) ]
            names = Set.fromList (map bindName rest)
            need = closureNsDeps rest (Set.intersection names (exprFreeVars body')) names
            -- (a function only the operators used goes with them; other
            -- bindings, a statement's, stay)
            kept = [ b | b <- rest, bindName b `Set.member` need || not (isLamValue (bindBody b)) ]
        in if null kept then body' else With body' kept
      _ -> mapChildren strip e

-- | Names that are handled as builtins (pattern-matched in tryBuiltin1 or
-- reduceApp).  Used by evalBindings to exclude false SCC dependency edges
-- when a module binding references a name that is also a builtin.
builtinNames :: Set.Set Text
builtinNames = Set.fromList (map primName prims) <> Set.fromList
  [ "len", "trim", "toUpper", "toLower", "toString", "toInt", "toFloat"
  , "abs", "float", "round", "floor", "ceil"
  , "tag", "fields", "fieldNames", "getField", "setField"
  , "replace", "slice", "indexOf", "split", "join"
  , "concat"
  , "error", "byteAt", "fromByte", "pack", "unpack", "unpackAt", "bitAnd", "bitOr", "bitXor"
  , "compiles", "reflect", "reflectWith", "runtime", "comptime", "comptimeWith"
  ]

-- | Builtins implemented by the C runtime (see Core.Builtins).
nativeBuiltinNames :: Set.Set Text
nativeBuiltinNames = runtimeBuiltinNames

-- Builtins that should fire before env lookup (by original name)
-- (the argument is already reduced)
tryBuiltin1 :: Text -> Expr -> Maybe Expr
-- truthiness of any constructor is known from its tag, whatever its fields
tryBuiltin1 "_truthy" x = case x of
  Record tag bs -> Just $ IntLit (if tag `elem` ["False", "Nil", "Nothing"] && null bs then 0 else 1)
  Lam _ _ -> Just (IntLit 1)
  rx -> foldPrim "_truthy" [rx]
-- len of a list or Maybe built from unknown elements
tryBuiltin1 "len" x = case x of
  Record "Nothing" _ -> Just $ IntLit 0
  Record "Just" _ -> Just $ IntLit 1
  rx | Just xs <- consToList rx -> Just $ IntLit (fromIntegral (length xs))
     | otherwise -> foldPrim "len" [rx]
tryBuiltin1 "abs" x = case x of
  IntLit n      -> Just $ IntLit (Prelude.abs n)
  FloatLit f    -> Just $ FloatLit (Prelude.abs f)
  SizedInt n w s -> Just $ sizedLit w s (Prelude.abs n)
  SizedFloat f w -> Just $ SizedFloat (Prelude.abs f) w
  _             -> Nothing
tryBuiltin1 n x
  | Just p <- lookupPrim n, primArity p == 1 = foldPrim n [x]
  | otherwise = Nothing


-- | Constant-fold a saturated builtin call whose arguments are known values,
-- using Core.Prim (the interpreter's definitions, which match the C
-- runtime).  A result that can't be
-- written as a literal (e.g. a string that isn't valid UTF-8) is left for
-- the runtime.  "if" and "toString" are prelude functions, not folded here.
foldPrim :: Text -> [Expr] -> Maybe Expr
foldPrim n args
  | n `elem` ["if", "toString"] = Nothing
  | Just p <- lookupPrim n, primArity p == length args, Just vs <- mapM exprToValue args =
      case runFold (primRun p vs) of
        Right v -> valueToExpr v
        -- Builtins are recognised by name, and a program may define its own
        -- function with a builtin's name (e.g. a module's `trim` on lists);
        -- so a failing call is left alone (if it really is the builtin, the
        -- runtime raises the same error).  `error` itself is the exception:
        -- it becomes an Error node, reported at compile time when certain.
        Left (FoldErr m) | n == "error" -> Just (Error m)
        Left _ -> Nothing
  | otherwise = Nothing

-- | A known value, if the expression is one.
exprToValue :: Expr -> Maybe Value
exprToValue e = case e of
  IntLit n -> Just (VInt n)
  SizedInt n w s -> Just (if w == 0 then VInt n else wrapSized (fromIntegral w) s n)
  FloatLit d -> Just (VFloat d)
  SizedFloat d w -> Just (if w == 32 then VFloat32 (realToFrac d) else VFloat d)
  StringLit t -> Just (VStr (encodeUtf8 t))
  Record tag bs
    | all (\b -> null (bindParams b) && bindDomain b `elem` [Value, Lazy]) bs ->
        VRec tag <$> mapM (\b -> (,) (bindName b) <$> exprToValue (bindBody b)) bs
  ListLit es -> listToValue <$> mapM exprToValue es
  _ -> Nothing

-- | A value as a literal expression, if it can be written as one.
valueToExpr :: Value -> Maybe Expr
valueToExpr v = case v of
  VInt n -> Just (IntLit n)
  VSized w s n -> Just (SizedInt n (fromIntegral w) s)
  VFloat d -> Just (FloatLit d)
  VFloat32 f -> Just (SizedFloat (realToFrac f) 32)
  -- (bytes that are not UTF-8 stay with the runtime: checked here, as
  -- decodeUtf8' (and bytestring's isValidUtf8) let a lone continuation
  -- byte, "\xA9", through into a Text whose bytes are not UTF-8, which the
  -- C backend then wrote wrongly)
  VStr b | validUtf8 b -> either (const Nothing) (Just . StringLit) (decodeUtf8' b)
         | otherwise -> Nothing
  VRec tag fs -> Record tag <$> mapM (\(n, fv) -> mkBind n <$> valueToExpr fv) fs
  _ -> Nothing

-- | Whether bytes are UTF-8: well-formed sequences, no overlong forms, no
-- surrogates, nothing past U+10FFFF.
validUtf8 :: BS.ByteString -> Bool
validUtf8 = go . BS.unpack
  where
    go [] = True
    go (a : r)
      | a < 0x80 = go r
      | a >= 0xC2 && a <= 0xDF = cont 1 r
      | a == 0xE0 = lead 0xA0 0xBF 1 r
      | a == 0xED = lead 0x80 0x9F 1 r
      | a >= 0xE1 && a <= 0xEF = cont 2 r
      | a == 0xF0 = lead 0x90 0xBF 2 r
      | a >= 0xF1 && a <= 0xF3 = cont 3 r
      | a == 0xF4 = lead 0x80 0x8F 2 r
      | otherwise = False
    lead lo hi n (c : r) | c >= lo && c <= hi = cont n r
    lead _ _ _ _ = False
    cont :: Int -> [Word8] -> Bool
    cont 0 r = go r
    cont n (c : r) | c >= 0x80 && c <= 0xBF = cont (n - 1) r
    cont _ _ = False

-- | A sized integer literal, wrapped exactly as the runtime wraps it.
sizedLit :: Integer -> Bool -> Integer -> Expr
sizedLit 0 s n = SizedInt n 0 s
sizedLit w s n = case wrapSized (fromInteger w) s n of
  VSized _ _ v -> SizedInt v w s
  _ -> SizedInt n w s

-- ── Binary operator reduction ─────────────────────────────────────

reduceBinOp :: Text -> Expr -> Expr -> Expr
-- Cons builds a list cell from any expressions
reduceBinOp ":" hd tl = Record "Cons" [mkBind "head" hd, mkBind "tail" tl]
-- Known operands: computed with Core.Prim (as the interpreter does)
reduceBinOp op l r
  | op `elem` binopNames, Just a <- exprToValue l, Just b <- exprToValue r =
      case runFold (binop op a b) of
        Right v | Just e <- valueToExpr v -> e
        Left (FoldErr m) -> Error m
        _ -> BinOp op l r
-- Arithmetic or ordering on functions is a type error
reduceBinOp op l r
  | isArith op || op `elem` ["<", ">", "<=", ">="]
  , Just ln <- valueKind l, Just rn <- valueKind r
  , ln == "function" || rn == "function"
  = Error (T.concat ["type error: cannot apply operator ", op, " to ", ln, " and ", rn])
-- Residual
reduceBinOp op l r = BinOp op l r

-- | The runtime type name of a fully-known value (as reported by runtime
-- type errors), or Nothing if the expression isn't a concrete value.
valueKind :: Expr -> Maybe Text
valueKind e | Just _ <- intVal e = Just "Int"
valueKind e | Just _ <- floatVal e = Just "Float"
valueKind (StringLit _) = Just "String"
valueKind (Record tag _) = Just (if T.null tag then "record" else tag)
valueKind (Lam _ _) = Just "function"
valueKind _ = Nothing

isArith :: Text -> Bool
isArith op = op `elem` ["+", "-", "*", "/", "%", "**"]

-- | Extract integer value from IntLit or SizedInt
intVal :: Expr -> Maybe Integer
intVal (IntLit n)       = Just n
intVal (SizedInt n _ _) = Just n
intVal _                = Nothing

-- | Extract float value from FloatLit or SizedFloat
floatVal :: Expr -> Maybe Double
floatVal (FloatLit d)    = Just d
floatVal (SizedFloat d _) = Just d
floatVal _               = Nothing

-- ── Field access ──────────────────────────────────────────────────

missingFieldPrefix :: Text
missingFieldPrefix = "the module has no "

-- | " (did you mean ...?)" for names that differ only in case, or that the
-- missing one starts or ends
similarNames :: Text -> [Text] -> Text
similarNames field names =
  case take 3 (nub [ n | n <- names, not (isPrivateName n)
                   , T.toLower n == T.toLower field
                     || (T.length field >= 3 && (T.toLower field `T.isPrefixOf` T.toLower n
                                                  || T.toLower field `T.isSuffixOf` T.toLower n)) ]) of
    [] -> ""
    ns -> " (did you mean " <> T.intercalate ", " ns <> "?)"

-- | Errors for missing module names somewhere in a reduced value
-- | For compiles: whether an expression compiles in an env (see reduceD)
-- | The types compiles checks code with: the prelude's (operators, and
-- builtins as the prelude declares them)
compilesTypeEnv :: TypeEnv
compilesTypeEnv = Map.union preludeBuiltinTypes (collectTypeEnv emptyEnv preludeBindings)

compilesHere :: Int -> Env -> Expr -> Bool
compilesHere d env e =
  let r = reduceD d env e
      bound n = Map.member n (envMap env) || Set.member n (envScope env)
                || n == "world" || isOperatorName n || Set.member n builtinNames
                || (not (T.null n) && isUpper (T.head n))
      unbound = filter (not . bound) (Set.toList (exprFreeVars e))
      -- a field of a record or module known here that it does not have
      missingField ex = case ex of
        FieldAccess (Record _ _) _ -> True
        FieldAccess (Namespace _) _ -> True
        Quote _ -> False
        _ -> any missingField (exprChildren ex)
      -- (in the reduced code, where a parameter given the world is world)
      worldOk = all (\p -> any (p `isPrefixOf`) (envWorld env)) (worldPaths r)
      worldPaths ex = case fieldChain ex of
        Just (Name "world", path) -> [path]
        Just (root, _) -> worldPaths root
        Nothing -> case ex of
          Quote _ -> []
          _ -> concatMap worldPaths (exprChildren ex)
      fieldChain ex = case ex of
        FieldAccess inner fld -> Just (go inner [fld])
        _ -> Nothing
        where go (FieldAccess i f') acc = go i (f' : acc)
              go root acc = (root, acc)
      tenv = compilesTypeEnv
      -- (with the builtins it names by their own names, whose types are
      -- the prelude's: toFloat gives a Maybe)
      builtinsIn ex = foldl (\acc n -> case builtinOf n of
                         Just b -> substExpr n (Name b) acc
                         Nothing -> acc) ex (Set.toList (exprFreeVars ex))
      builtinOf n = case envLookup n env of
        Just (Builtin b) -> Just b
        Just (Name m) | isBuiltinRef env m -> Just (stripShadowPrefix m)
        _ | stripShadowPrefix n /= n, isBuiltinRef env n -> Just (stripShadowPrefix n)
        _ -> Nothing
      typeErrs = checkOperands tenv Nothing "compiles" (builtinsIn r)
                 ++ checkOperands tenv Nothing "compiles" (builtinsIn e)
      -- (operators the reducer could not apply to the values given)
      typeError ex = case ex of
        Error m -> "type error" `T.isPrefixOf` m
        Quote _ -> False
        _ -> any typeError (exprChildren ex)
  in null unbound && null (missingFieldErrors r) && not (missingField r) && worldOk
     && null typeErrs && not (typeError r)

missingFieldErrors :: Expr -> [Text]
missingFieldErrors e = case e of
  Error m | missingFieldPrefix `T.isPrefixOf` m -> [m]
  Quote _ -> []
  _ -> concatMap missingFieldErrors (exprChildren e)

reduceFieldAccess :: Expr -> Text -> Expr
reduceFieldAccess (Record _ bs) field =
  case [bindBody b | b <- bs, bindName b == field] of
    (v:_) -> v
    []    -> -- Try positional: _0, _1, ...
      case T.stripPrefix "_" field >>= readMaybeInt of
        Just i | i < length bs -> bindBody (bs !! i)
        _ -> FieldAccess (Record "" bs) field
  where
    readMaybeInt t = case reads (T.unpack t) of
      [(n, "")] -> Just n
      _ -> Nothing
reduceFieldAccess (Namespace bs) field
  -- a module's _-prefixed bindings are its own: not readable from outside
  -- (its functions reach them by name, never through a field)
  | isPrivateName field, any ((== field) . bindName) bs =
      Error (field <> " is private to its module (names starting with _ are not exported)")
reduceFieldAccess (Namespace bs) field =
  let valueBs = [b | b <- bs, bindDomain b == Value || bindDomain b == Lazy]
  in case [(wrapLambda (bindParams b) (bindBody b)) | b <- valueBs, bindName b == field] of
    (v:_) ->
      -- (and the operators they use: a module's own (+), used infix)
      let refs x = Set.union (exprFreeVars x) (allOpNames x)
          fvs = refs v
          nsNames = Set.fromList (map bindName valueBs)
          directDeps = Set.intersection fvs nsNames
          allDeps = closureNsDepsBy refs valueBs directDeps nsNames
          depBs = [b | b <- valueBs, bindName b `Set.member` allDeps]
          in if Set.null allDeps
         then v
         else With v depBs
    -- (a module whose bindings are all known: reading a name it does not
    -- have can only fail; reported where it is reduced)
    [] | not (any ((== "...") . bindName) bs), not (null valueBs) ->
           Error (missingFieldPrefix <> field <> similarNames field (map bindName valueBs))
    []    -> FieldAccess (Namespace bs) field
-- A field of a record with definitions bound around it (what the
-- interpreter gave, a bundle's record with the helpers a function in it
-- uses): the field, with the definitions it uses around it. The others are
-- values and functions, so dropping them drops no effect.
reduceFieldAccess (With r@(Record _ _) bs) field
  | all (\b -> bindDomain b `elem` [Value, Lazy]) bs
  , FieldAccess _ _ <- reduceFieldAccess r field = FieldAccess (With r bs) field
  | all (\b -> bindDomain b `elem` [Value, Lazy]) bs =
      let v = reduceFieldAccess r field
          names = Set.fromList (map bindName bs)
          need = closureNsDeps bs (exprFreeVars v) names
          kept = [ b | b <- bs, bindName b `Set.member` need ]
      in if null kept then v else With v kept
-- A field of a record updated at run time (r <- {f = v} becomes
-- setField r "f" v): f itself is v, another field is read from r. Field
-- positions (_0, _1, ...) may shift, so those are left alone; and v is used
-- in place of the whole update only when r is a plain name or a field of
-- one, so no effect of computing r is dropped.
reduceFieldAccess (App (App (App sf r) (StringLit f)) v) field
  | isSetField sf, not (positional field) =
      if field == f
        then (if atomic r then v else FieldAccess (App (App (App sf r) (StringLit f)) v) field)
        else reduceFieldAccess r field
  where
    isSetField (Name "setField") = True
    isSetField (Builtin "setField") = True
    isSetField _ = False
    positional t = case T.uncons t of
      Just ('_', rest) -> not (T.null rest) && T.all isDigit rest
      _ -> False
    atomic (Name _) = True
    atomic (FieldAccess x _) = atomic x
    atomic (App (App (App sf' x) (StringLit _)) y) = isSetField sf' && atomic x && atomic y
    atomic x = isConcrete x
reduceFieldAccess e field = FieldAccess e field

-- | A module-private name: _ then a letter (_0, _1 are tuple positions).
isPrivateName :: Text -> Bool
isPrivateName n = case T.uncons n of
  Just ('_', rest) -> maybe False (\(c, _) -> isAlpha c) (T.uncons rest)
  _ -> False

-- | Compute transitive closure of namespace binding dependencies.
-- Given a set of directly needed names and the full set of namespace names,
-- expand to include all transitively referenced namespace bindings.
closureNsDeps :: [Binding] -> Set.Set Text -> Set.Set Text -> Set.Set Text
closureNsDeps = closureNsDepsBy exprFreeVars

-- | closureNsDeps, with what a binding refers to given
closureNsDepsBy :: (Expr -> Set.Set Text) -> [Binding] -> Set.Set Text -> Set.Set Text -> Set.Set Text
closureNsDepsBy refs bs pending nsNames = go pending Set.empty
  where
    bMap = Map.fromList [(bindName b, b) | b <- bs]
    go todo visited
      | Set.null todo = visited
      | otherwise =
          let new = Set.difference todo visited
              visited' = Set.union visited new
              newFvs = Set.unions [ refs (wrapLambda (bindParams b) (bindBody b))
                                  | n <- Set.toList new
                                  , Just b <- [Map.lookup n bMap] ]
              todo' = Set.intersection newFvs nsNames
          in go todo' visited'

-- | Record update: base <- {overrides}
reduceRecordUpdate :: Expr -> Expr -> Expr
reduceRecordUpdate (Record tag bs) updates =
  let overrides = case updates of
        Record _ obs   -> obs
        Namespace obs  -> obs
        _              -> []
      overrideMap = Map.fromList [(bindName o, o) | o <- overrides]
      -- Replace existing fields in-place, then append new ones
      updated = map (\b -> case Map.lookup (bindName b) overrideMap of
                       Just o  -> o
                       Nothing -> b) bs
      existingNames = Set.fromList [bindName b | b <- bs]
      newFields = filter (\o -> not (bindName o `Set.member` existingNames)) overrides
  in Record tag (updated ++ newFields)
reduceRecordUpdate (Namespace bs) updates =
  let overrides = case updates of
        Record _ obs   -> obs
        Namespace obs  -> obs
        _              -> []
      overrideMap = Map.fromList [(bindName o, o) | o <- overrides]
      updated = map (\b -> case Map.lookup (bindName b) overrideMap of
                       Just o  -> o
                       Nothing -> b) bs
      existingNames = Set.fromList [bindName b | b <- bs]
      newFields = filter (\o -> not (bindName o `Set.member` existingNames)) overrides
  in Namespace (updated ++ newFields)
-- A record known only at runtime (e.g. a fold accumulator): apply each
-- update with setField, which has the same semantics (replace a field in
-- place, append a new one, keep the tag). Neither backend implements a
-- residual `<-`.
reduceRecordUpdate l (Record _ obs) | all simpleField obs =
  foldl (\acc o -> App (App (App (Builtin "setField") acc) (StringLit (bindName o)))
                        (foldr Lam (bindBody o) (bindParams o)))
        l obs
  where simpleField o = bindDomain o == Value || bindDomain o == Lazy
reduceRecordUpdate l r = BinOp "<-" l r

-- ── Case/pattern matching ─────────────────────────────────────────

reduceCase :: Int -> Env -> Expr -> [Alt] -> Expr
reduceCase _ _ scrut [] = 
  let msg = "non-exhaustive pattern match on: " <> T.pack (prettyExpr 0 scrut)
  in Error msg
reduceCase d env scrut (Alt pat mGuard body : rest) =
  case matchPat pat scrut of
    Nothing -> reduceCase d env scrut rest
    Just binds ->
      -- Alpha-rename bound names that collide with free vars in env values
      -- to prevent variable capture (e.g. filter's Cons 't' capturing outer 't').
      let boundNames = Set.fromList (map fst binds)
          envValFVs = envFVCache env
          captured = Set.intersection boundNames envValFVs
          (binds', body', mGuard') =
            if Set.null captured then (binds, body, mGuard)
            else let allNames = Set.unions [ boundNames, envValFVs
                                           , Map.keysSet (envMap env)
                                           , exprAllVars body
                                           , maybe Set.empty exprAllVars mGuard ]
                     renames = Set.foldl' (\s v ->
                       let fresh = freshName v (Set.unions [allNames, Set.fromList (map snd s)])
                       in (v, fresh) : s) [] captured
                     applyR e = foldl (\e' (old, new) -> substExpr old (Name new) e') e renames
                     renameBind (n, v) = case lookup n renames of
                       Just n' -> (n', v)
                       Nothing -> (n, v)
                 in (map renameBind binds, applyR body, fmap applyR mGuard)
          env' = foldl (\e (n,v) -> envInsert n v e) env binds'
      in case mGuard' of
        Nothing -> reduceD d env' body'
        Just g  ->
          let g' = forceThunk d env' (reduceD d env' g)
          in case g' of
            IntLit 0 -> reduceCase d env scrut rest
            IntLit _ -> reduceD d env' body'
            _        -> reduceCase d env scrut rest

-- | Resolve a match on a value that is only partly known: a constructor
-- whose fields are not all known (Cons x Nil with x unknown), or a match
-- whose branches all give known constructors (case of case: default d
-- (head xs) becomes one match on xs). Nothing when it must stay a runtime
-- match. Fields that run effects are never dropped or duplicated.
knownCase :: Int -> Env -> Expr -> [Alt] -> Maybe Expr
knownCase d env scrut alts = case scrut of
  Record _ bs | not (any (hasEffect env . bindBody) bs) -> pick alts
  -- a constructor under let bindings (from an earlier known match)
  With inner@(Record _ _) lets
    | all (\b -> bindDomain b == Value && not (hasEffect env (bindBody b))) lets
    , let names = Set.fromList (map bindName lets)
    , Set.disjoint names (envFVCache env), Set.disjoint names altsFVs
    , not (any (\n -> Map.member n (envMap env)) (Set.toList names))
    -> let env' = foldl (\e b -> (envInsert (bindName b) (Name (bindName b)) e)
                                   { envLetBound = Set.insert (bindName b) (envLetBound e) }) env lets
       in (\r -> With r lets) <$> knownCase d env' inner alts
  Case inner innerAlts
    | length innerAlts <= 8
    , all (\(Alt _ _ b) -> isKnownShape b) innerAlts
    , let pvs = Set.unions [ patVars p | Alt p _ _ <- innerAlts ]
    , Set.disjoint pvs (envFVCache env), Set.disjoint pvs altsFVs
    -> do
      alts' <- mapM (\(Alt p g b) ->
                 let envP = Set.foldl' (flip envDelete) env (patVars p)
                 in Alt p g <$> knownCase d envP b alts) innerAlts
      pure (Case inner alts')
  _ -> Nothing
  where
    altsFVs = altsFreeVars alts
    pick [] = Nothing
    pick (Alt p g body : rest) = case matchKnown p scrut of
      KNo -> pick rest
      KYes | Nothing <- g, Just binds <- matchPat p scrut -> Just (bindFields binds body)
      _ -> Nothing
    -- The pattern's variables get fresh names; a known field is substituted,
    -- any other is let-bound (a name the reducer leaves in place must be
    -- bound at run time).
    bindFields binds body =
      let -- (taken: a name of env's, or in the code, or given already;
          -- env's names are looked up, not copied)
          local0 = Set.unions (exprAllVars body : map (exprAllVars . snd) binds)
          taken local n = Map.member n (envMap env) || Set.member n (envFVCache env)
                          || Set.member n local
          (named, _) = foldl (\(acc, local) (n, v) ->
                          let f = freshNameAvoiding n (taken local)
                          in (acc ++ [(n, f, v)], Set.insert f local)) ([], local0) binds
          body' = foldl (\e (n, f, _) -> substExpr n (Name f) e) body named
          env' = foldl (\e (_, f, v) ->
                   if substitutable v
                     then (envInsert f v e) { envLetBound = Set.delete f (envLetBound e) }
                     else (envInsert f (Name f) e) { envLetBound = Set.insert f (envLetBound e) })
                   env named
          result = reduceD d env' body'
          lets = [ Binding Value f [] v Nothing
                 | (_, f, v) <- named, not (substitutable v), f `Set.member` exprFreeVars result ]
      in if null lets then result else With result lets
    substitutable v = isConcrete v || case v of { Name _ -> True; _ -> False }
    isKnownShape e = case e of
      Record _ _ -> True
      With r@(Record _ _) _ -> isKnownShape r
      Case _ as -> all (\(Alt _ _ b) -> isKnownShape b) as
      _ -> not (isResidual e)
    altsFreeVars as = Set.unions
      [ Set.difference (Set.union (exprFreeVars b) (maybe Set.empty exprFreeVars g)) (patVars p)
      | Alt p g b <- as ]

data KnownMatch = KYes | KNo | KUnknown

-- | Whether a pattern matches a partly known value: certainly, certainly
-- not, or only known at runtime.
matchKnown :: Pat -> Expr -> KnownMatch
matchKnown PWild _ = KYes
matchKnown (PVar _) _ = KYes
matchKnown (PRec tag fields) (Record rtag bs)
  | T.null tag || tag == rtag = allOf
      [ case [ bindBody b | b <- bs, bindName b == fname ] of
          (v:_) -> matchKnown fp v
          [] -> case T.stripPrefix "_" fname >>= readMaybe . T.unpack of
            Just idx | (idx :: Int) >= 0, idx < length bs -> matchKnown fp (bindBody (bs !! idx))
            _ -> KNo
      | (fname, fp) <- fields ]
  | otherwise = KNo
matchKnown (PList [] Nothing) (Record t _) = if t == "Nil" then KYes else KNo
matchKnown (PList (p:ps) r) (Record "Cons" bs) =
  case ([ bindBody b | b <- bs, bindName b == "head" ], [ bindBody b | b <- bs, bindName b == "tail" ]) of
    (h:_, t:_) -> allOf [matchKnown p h, matchKnown (PList ps r) t]
    _ -> KNo
matchKnown (PList (_:_) _) (Record _ _) = KNo
matchKnown (PList [] (Just _)) _ = KYes
matchKnown p e
  | isResidual e = KUnknown
  | otherwise = maybe KNo (const KYes) (matchPat p e)

allOf :: [KnownMatch] -> KnownMatch
allOf ms
  | any isNo ms = KNo
  | all isYes ms = KYes
  | otherwise = KUnknown
  where isNo KNo = True
        isNo _ = False
        isYes KYes = True
        isYes _ = False

matchPat :: Pat -> Expr -> Maybe [(Text, Expr)]
matchPat PWild _ = Just []
matchPat (PVar v) e = Just [(v, e)]
matchPat (PLit (IntLit a)) (IntLit b)       | a == b = Just []
matchPat (PLit (IntLit a)) (SizedInt b _ _) | a == b = Just []
matchPat (PLit (FloatLit a)) (FloatLit b)   | a == b = Just []
matchPat (PLit (FloatLit a)) (SizedFloat b _) | a == b = Just []
matchPat (PLit (StringLit a)) (StringLit b) | a == b = Just []
matchPat (PRec tag fields) (Record rtag bs)
  | tag == rtag || T.null tag =
    let matchField (fname, fpat) =
          case [bindBody b | b <- bs, bindName b == fname] of
            (v:_) -> matchPat fpat v
            []    ->
              -- Positional fallback: _0, _1, ... map to Nth non-tag field
              case T.stripPrefix "_" fname >>= readMaybe . T.unpack of
                Just idx
                  | (idx :: Int) >= 0, idx < length bs -> matchPat fpat (bindBody (bs !! idx))
                _ -> Nothing
    in fmap concat (mapM matchField fields)
-- (True matches 1 and False 0 too: comparisons give 1 or 0)
matchPat (PRec "True" []) (IntLit 1) = Just []
matchPat (PRec "True" []) (SizedInt 1 _ _) = Just []
matchPat (PRec "False" []) (IntLit 0) = Just []
matchPat (PRec "False" []) (SizedInt 0 _ _) = Just []
matchPat (PList [] Nothing) (Record "Nil" _) = Just []
matchPat (PList (p:ps) mrest) (Record "Cons" bs) = do
  hd <- case [bindBody b | b <- bs, bindName b == "head"] of
          (v:_) -> Just v
          []    -> Nothing
  tl <- case [bindBody b | b <- bs, bindName b == "tail"] of
          (v:_) -> Just v
          []    -> Nothing
  hbinds <- matchPat p hd
  tbinds <- matchPat (PList ps mrest) tl
  pure (hbinds ++ tbinds)
matchPat (PList [] (Just restVar)) e = Just [(restVar, e)]
matchPat _ _ = Nothing

-- ── Helpers ───────────────────────────────────────────────────────

-- | Wrap parameters as lambdas
wrapLambda :: [Text] -> Expr -> Expr
wrapLambda ps body = foldr Lam body ps

-- | Force a thunk (unwrap Thunk wrapper and reduce)
forceThunk :: Int -> Env -> Expr -> Expr
forceThunk d env (Thunk e) = forceThunk d env (reduceD d env e)
forceThunk _ _   e         = e

-- | Apply environment bindings to an expression without reducing it
-- (for capturing bindings in deferred thunks)
applyEnv :: Int -> Env -> Expr -> Expr
applyEnv _ _ e = e  -- simplified: thunks capture by closure in codegen

-- | List literal to Cons/Nil encoding
listToCons :: [Expr] -> Expr
listToCons []     = Record "Nil" []
listToCons (x:xs) = Record "Cons" [mkBind "head" x, mkBind "tail" (listToCons xs)]

-- | Convert a Cons/Nil list back to a Haskell list
consToList :: Expr -> Maybe [Expr]
consToList (Record "Nil" _) = Just []
consToList (Record "Cons" bs) = do
  h <- fieldLookup "head" bs
  t <- fieldLookup "tail" bs
  rest <- consToList t
  Just (h : rest)
consToList _ = Nothing

-- ── FFI annotation processing ──────────────────────────────────────

-- | Process FFI descriptors and modify a namespace.
-- Extracts struct descriptors from a Cons list, generates constructor
-- bindings, patches CPtr→CStruct in existing CFunction signatures.
ffiApply :: Expr -> Expr -> Expr
ffiApply descriptors (Namespace bindings) =
  case consToList descriptors of
    Just items ->
      let structDescs = concatMap extractStructDesc items
          outDescs = concatMap extractOutDesc items
          opaqueDescs = concatMap extractOpaqueDesc items
          retDescs = concatMap extractRetDesc items
          ctorBindings = concatMap ffiCtorBindings structDescs
          -- Extract header from existing CFunction bindings for accessor generation
          hdr = case [h | Binding { bindBody = CFunction h _ _ _ _ } <- bindings] of
                  (h:_) -> h
                  []    -> ""
          opaqueBindings = concatMap (ffiOpaqueBindings hdr) opaqueDescs
          patchedBindings = map (patchRet retDescs . patchCFunBinding structDescs . patchOutParams outDescs) bindings
      in Namespace (patchedBindings ++ ctorBindings ++ opaqueBindings)
    Nothing -> Namespace bindings  -- couldn't parse descriptors, return as-is
ffiApply _ ns = ns

-- | Extract a struct descriptor from a Record.
-- Expected: {_ffi = "struct"; name = "Name"; fields = [{name = "x"; ctype = "int32"}; ...]}
extractStructDesc :: Expr -> [(Text, [(Text, CType)])]
extractStructDesc (Record _ bs) = case fieldLookup "_ffi" bs of
  Just (StringLit "struct") -> case fieldLookup "name" bs of
    Just (StringLit name) -> case fieldLookup "fields" bs >>= consToList of
      Just fieldExprs ->
        let fields = concatMap extractCField fieldExprs
        in [(name, fields)]
      Nothing -> []
    _ -> []
  _ -> []
extractStructDesc _ = []

-- | Extract a (name, CType) pair from a field descriptor Record.
extractCField :: Expr -> [(Text, CType)]
extractCField (Record _ bs) =
  case (fieldLookup "name" bs, fieldLookup "ctype" bs) of
    (Just (StringLit n), Just (StringLit ct)) ->
      case parseCTypeStr ct of
        Just ctype -> [(n, ctype)]
        Nothing    -> []
    _ -> []
extractCField _ = []

-- | Parse a C type string to CType.
parseCTypeStr :: Text -> Maybe CType
parseCTypeStr "int8"    = Just (CInt 8)
parseCTypeStr "int16"   = Just (CInt 16)
parseCTypeStr "int32"   = Just (CInt 32)
parseCTypeStr "int"     = Just (CInt 32)
parseCTypeStr "int64"   = Just (CInt 64)
parseCTypeStr "long"    = Just CLong
parseCTypeStr "uint8"   = Just (CUInt 8)
parseCTypeStr "uint16"  = Just (CUInt 16)
parseCTypeStr "uint32"  = Just (CUInt 32)
parseCTypeStr "uint64"  = Just (CUInt 64)
parseCTypeStr "float"   = Just CFloat
parseCTypeStr "float32" = Just CFloat32
parseCTypeStr "float64" = Just CFloat
parseCTypeStr "double"  = Just CFloat
parseCTypeStr "string"  = Just CString
parseCTypeStr "void"    = Just CVoid
parseCTypeStr "ptr"     = Just (CPtr "")  -- (an untyped pointer)
parseCTypeStr s
  | "ptr:" `T.isPrefixOf` s = Just (CPtr (T.drop 4 s))
  | otherwise = Nothing

-- | Generate constructor binding(s) for a struct descriptor.
-- make_Name x y = {x = x; y = y}
ffiCtorBindings :: (Text, [(Text, CType)]) -> [Binding]
ffiCtorBindings (name, fields) =
  let ctorName = "make_" <> name
      fieldNames = map fst fields
      recordExpr = Record "" [ mkBind fn (Name fn) | fn <- fieldNames ]
      body = foldr Lam recordExpr fieldNames
  in [ mkBind ctorName body ]

-- | Patch CFunction bindings: replace CPtr with CStruct where struct is known.
patchCFunBinding :: [(Text, [(Text, CType)])] -> Binding -> Binding
patchCFunBinding structs b = b { bindBody = patchCFunExpr structs (bindBody b) }

patchCFunExpr :: [(Text, [(Text, CType)])] -> Expr -> Expr
patchCFunExpr structs (CFunction hdr fn ret params isStd) =
  CFunction hdr fn (patchCType structs ret) (map (patchCType structs) params) isStd
patchCFunExpr _ e = e

-- | Replace CPtr "Name" with CStructPtr when a matching struct descriptor exists.
-- Strips const/struct qualifiers and trailing parameter names so that
-- e.g. CPtr "const SDL_Rect p" matches "SDL_Rect".
patchCType :: [(Text, [(Text, CType)])] -> CType -> CType
patchCType structs (CPtr ptrName) =
  let stripped = stripPtrQualifiers ptrName
  in case lookup stripped structs of
    Just fields -> CStructPtr stripped fields
    Nothing -> CPtr ptrName
patchCType structs (CStruct sname oldFields) =
  case lookup sname structs of
    Just fields -> CStruct sname fields
    Nothing -> CStruct sname oldFields
patchCType _ t = t

-- | Strip C type qualifiers and trailing parameter name from a pointer type.
-- "const Point p" → "Point", "const SDL_Rect" → "SDL_Rect", "Point" → "Point"
stripPtrQualifiers :: Text -> Text
stripPtrQualifiers t =
  let ws = T.words t
      noQuals = filter (\w -> w /= "const" && w /= "struct" && w /= "volatile") ws
  in case noQuals of
    []  -> t
    [w] -> w
    -- If multiple words remain after removing qualifiers, the last one is likely
    -- the parameter name (e.g. "Point p" → "Point")
    _   -> T.unwords (init noQuals)

-- | Extract out-parameter descriptors.
-- Expected: {_ffi = "out"; func = "name"; params = [{index = 1; ctype = "int32"}; ...]}
extractOutDesc :: Expr -> [(Text, [(Int, CType)])]
extractOutDesc (Record _ bs) = case fieldLookup "_ffi" bs of
  Just (StringLit kind) | kind `elem` ["out", "bytes"] -> case fieldLookup "func" bs of
    Just (StringLit funcName) -> case fieldLookup "params" bs >>= consToList of
      Just paramExprs ->
        let params = concatMap extractOutParam paramExprs
        in [(funcName, params)]
      Nothing -> []
    _ -> []
  _ -> []
extractOutDesc _ = []

-- | Extract a (index, CType) pair from an out-param descriptor.
extractOutParam :: Expr -> [(Int, CType)]
extractOutParam (Record _ bs) =
  case (fieldLookup "index" bs, fieldLookup "ctype" bs) of
    (Just (IntLit idx), Just (StringLit ct)) ->
      case parseCTypeStr ct of
        Just ctype -> [(fromIntegral idx, ctype)]
        Nothing    -> []
    _ -> []
extractOutParam _ = []

-- | Patch CFunction bindings to mark specified params as out-params.
patchOutParams :: [(Text, [(Int, CType)])] -> Binding -> Binding
patchOutParams outDescs b =
  let fn = bindName b
  in case lookup fn outDescs of
    Just paramPatches -> b { bindBody = patchOutExpr paramPatches (bindBody b) }
    Nothing -> b

patchOutExpr :: [(Int, CType)] -> Expr -> Expr
patchOutExpr patches (CFunction hdr fn ret params isStd) =
  let params' = zipWith (\i p -> case lookup i patches of
                                   Just ct -> COut ct
                                   Nothing -> p) [0..] params
  in CFunction hdr fn ret params' isStd
patchOutExpr _ e = e

-- | Return-value descriptors: bytes with a length out-parameter
-- ({_ffi = "bytes"; func; len = i; free = "fn"}) and non-null strings
-- ({_ffi = "nonnull"; func}).
extractRetDesc :: Expr -> [(Text, Either (Int, Text) ())]
extractRetDesc (Record _ bs) = case (fieldLookup "_ffi" bs, fieldLookup "func" bs) of
  (Just (StringLit "bytes"), Just (StringLit fn))
    | Just (IntLit i) <- fieldLookup "len" bs ->
        let fr = case fieldLookup "free" bs of
              Just (StringLit f) -> f
              _ -> ""
        in [(fn, Left (fromIntegral i, fr))]
  (Just (StringLit "nonnull"), Just (StringLit fn)) -> [(fn, Right ())]
  _ -> []
extractRetDesc _ = []

patchRet :: [(Text, Either (Int, Text) ())] -> Binding -> Binding
patchRet descs b = case (lookup (bindName b) descs, bindBody b) of
  (Just (Left (i, fr)), CFunction hdr fn _ params isStd)
    | i >= 0, i < length params ->
        let lenTy = case params !! i of
              CPtr t -> stripPtrQualifiers t
              _ -> "size_t"
            params' = [ if k == i then CLenOut lenTy else p | (k, p) <- zip [0 ..] params ]
        in b { bindBody = CFunction hdr fn (CBytes i fr) params' isStd }
  (Just (Right ()), CFunction hdr fn CString params isStd) ->
        b { bindBody = CFunction hdr fn CStrNonNull params isStd }
  _ -> b

-- | Extract opaque type descriptors.
-- Expected: {_ffi = "opaque"; name = "Name"; accessors = [{field = "x"; ctype = "int32"}; ...]; include = "<header.h>" (optional)}
extractOpaqueDesc :: Expr -> [(Text, Text, [(Text, CType)])]
extractOpaqueDesc (Record _ bs) = case fieldLookup "_ffi" bs of
  Just (StringLit "opaque") -> case fieldLookup "name" bs of
    Just (StringLit name) ->
      let incl = case fieldLookup "include" bs of
                   Just (StringLit i) -> i
                   _                  -> ""
      in case fieldLookup "accessors" bs >>= consToList of
        Just accExprs ->
          let accs = concatMap extractCField accExprs
          in [(name, incl, accs)]
        Nothing -> [(name, incl, [])]
    _ -> []
  _ -> []
extractOpaqueDesc _ = []

-- | Generate accessor bindings for an opaque type.
-- Each accessor becomes a CFunction with C name "__acc:StructType:field.path".
-- The codegen detects this prefix and generates an inline C accessor function.
-- If an include path is specified, it overrides the default header.
ffiOpaqueBindings :: Text -> (Text, Text, [(Text, CType)]) -> [Binding]
ffiOpaqueBindings defaultHdr (typeName, incl, accessors) =
  map mkAccessor accessors
  where
    accHdr = if T.null incl then defaultHdr else stripAngleBrackets incl
    isStd = not (T.null incl) && (T.head incl == '<')
    stripAngleBrackets t
      | T.head t == '<' && T.last t == '>' = T.init (T.tail t)
      | otherwise = t
    mkAccessor (fieldPath, ctype) =
      let accName = typeName <> "_" <> T.replace "." "_" fieldPath
          cName = "__acc:" <> typeName <> ":" <> fieldPath
      in mkBind accName (CFunction accHdr cName ctype [CPtr typeName] isStd)

-- | Expand spread bindings ({...} = expr).
-- A spread binding has bindName "..." and body is the source expression.
-- If the body is a Namespace or Record, each field becomes its own binding.
-- Internal cross-references get unique prefixed names so that user definitions
-- with the same name don't shadow the internal implementation.
expandSpreads :: [Binding] -> [Binding]
expandSpreads bs = concatMap expand bs
  where
    -- the operators the program extends: its own, and its spread imports'
    extended = Set.unions (definedOperators [b | b <- bs, bindName b /= "..."]
                           : [ definedOperators ns | b <- bs, bindName b == "...", Just ns <- [resolveNS (bindBody b)] ])
    -- Map from binding name to body, for resolving Name references
    nameMap = Map.fromList [(bindName b, bindBody b) | b <- bs]

    expand b
      | bindName b == "..." = spreadFields (bindBody b)
      | otherwise = [b]

    spreadFields expr = case resolveNS expr of
      Just ns ->
        let -- Only rename lowercase/operator names — uppercase names are
            -- types/constructors and must keep their original names for
            -- type checking and pattern matching.
            shouldRename n = not (T.null n) && not (isUpper (T.head n))
            -- Names eligible for shadow-protection renaming
            nsNames = Set.fromList [bindName d | d <- ns, shouldRename (bindName d)]
            -- (the operators it extends: the prelude's, bound to their
            -- primitives, are not)
            nsOps = definedOperators ns
            -- Unique prefix based on hash of all binding names
            prefix = "_S" <> T.pack (show (nsHash ns)) <> "_"
            -- Rename function: only renames names in the rename set
            ren n = if n `Set.member` nsNames then prefix <> n else n
            -- Internal bindings with unique prefixed names (only for renameable)
            internalBs = concatMap (mkInternal ren nsNames nsOps) ns
            -- Alias bindings: concat = Name "_S123_concat"
            -- (a module's private names are not spread into scope; the
            -- prelude's are, since the compiler's rewrites name them)
            aliasBs = [Binding (bindDomain d) (bindName d) []
                         (Name (prefix <> bindName d)) (bindPos d)
                      | d <- ns
                      , bindDomain d `elem` [Value, Lazy]
                      , shouldRename (bindName d)
                      , expr == Name "_prelude" || not (isPrivateName (bindName d))]
            -- Bindings that are NOT renamed: types/constructors + non-value
            passThroughBs = [d | d <- ns
                            , bindDomain d `notElem` [Value, Lazy]
                              || not (shouldRename (bindName d))]
        in internalBs ++ aliasBs ++ passThroughBs
      Nothing -> []

    resolveNS (Namespace ns) = Just ns
    resolveNS (Record _ rs)  = Just rs
    resolveNS (Name n)       = case Map.lookup n nameMap of
      Just (Namespace ns) -> Just ns
      Just (Record _ rs)  -> Just rs
      _ -> Nothing
    resolveNS _ = Nothing

    mkInternal ren nsNames nsOps d
      | bindDomain d `elem` [Value, Lazy]
      , n <- bindName d
      , not (T.null n), not (isUpper (T.head n)) =
          let body = wrapLambda (bindParams d) (bindBody d)
              body' = primOperatorsOutside (Set.difference extended nsOps) (renameNsRefs ren nsNames body)
          in [Binding (bindDomain d) (ren n) [] body' (bindPos d)]
      | otherwise = []

    -- Simple hash of namespace binding names for unique prefix
    nsHash ns = abs $ foldl' (\h b -> h `xor` textHash (bindName b)) 0 ns
    textHash t = T.foldl' (\h c -> h * 31 + ord c) 0 t


-- ── Hoisting imported modules ────────────────────────────────────

-- | A module imported by name (m = import "...") is a namespace bound at
-- the top level. Its functions refer to their siblings as free names, so
-- each place one of them is inlined used to carry its own copy of every
-- sibling it reaches (a module's private helpers were copied into each
-- call site). Here each function of such a module becomes a top-level
-- binding of its own, under a unique hidden name (_S<n>_M_name), and the
-- module keeps an alias to it: everything inlined
-- then refers to the one shared definition.
--
-- Only functions and values whose module dependencies are hoisted too
-- move. Moved code uses hidden copies of the module's constructors (their
-- tags are in their definitions, so the copies build the same records).
-- Nested modules (imports inside a module) are hoisted in turn.
--
-- A module's copies of prelude helpers (_S<n>_fold, ...) are the same as
-- the program's own, so its functions use those. Bindings named like a
-- builtin (a module's own trim, which may call the builtin trim) stay in
-- the module, where that name means what it did.
hoistModules :: [Binding] -> [Binding]
hoistModules bs0 = map pinModule (go Set.empty bs0)
  where
    -- (what stays in an imported module, not moved, keeps the operators
    -- it was written with too: inlined into the program, a + of its
    -- would otherwise be the program's extension of +)
    pinModule b = case bindBody b of
      Namespace ns | bindDomain b == Value, fromElsewhere b ns ->
        let ops = Set.difference extended (definedOperators ns)
            pin d | bindDomain d `elem` [Value, Lazy] = d { bindBody = primOperatorsOutside ops (bindBody d) }
                  | otherwise = d
        in b { bindBody = Namespace (map pin ns) }
      _ -> b
    -- (a module written in another file: not a block of the program's own)
    fromElsewhere b ns = case bindPos b of
      Just p -> any (\d -> maybe False ((/= srcFile p) . srcFile) (bindPos d)) ns
      Nothing -> False
    topNames = Set.fromList (map bindName bs0)
    extended = definedOperators bs0
    -- the prelude's copies, and its constructors (Just, Cons, ...)
    shared n = n `Set.member` topNames
      && ("_S" `T.isPrefixOf` n || maybe False (isUpper . fst) (T.uncons n))
    -- (the reducer recognises builtins by name, also under a _S<n>_ prefix)
    clashes n = n `Set.member` runtimeBuiltinNames
    go done bs = case [b | b <- bs, isModule done b] of
      [] -> bs
      (m:_) ->
        let (hoisted0, m') = hoistOne m
            -- (already hoisted from an identical module elsewhere)
            present = Set.fromList [ (bindName b, show (bindDomain b)) | b <- bs ]
            hoisted = [ h | h <- hoisted0, not ((bindName h, show (bindDomain h)) `Set.member` present) ]
            bs' = concatMap (\b -> if bindName b == bindName m && bindDomain b == bindDomain m
                                    then hoisted ++ [m'] else [b]) bs
        in go (Set.insert (bindName m) done) bs'
    isModule done b = bindDomain b == Value && null (bindParams b)
      && not (bindName b `Set.member` done)
      && case bindBody b of
           Namespace ns -> not (any (hasModuleRef . bindBody) ns) && any movable ns
           _ -> False
    hasModuleRef e = any ("__mod_" `T.isPrefixOf`) (Set.toList (exprAllVars e))
    movable d = bindDomain d `elem` [Value, Lazy] && isIdent (bindName d)
    isIdent n = case T.uncons n of
      Just (c, _) -> c == '_' || (c >= 'a' && c <= 'z')
      Nothing -> False

    hoistOne m = case bindBody m of
      Namespace ns ->
        let valueNames = Set.fromList [bindName d | d <- ns, bindDomain d `elem` [Value, Lazy], not (shared (bindName d))]
            -- constructor functions and nullary constructors (not a union's
            -- own binding, which would declare its constructors again)
            ctorNames = Set.fromList [bindName d | d <- ns, bindDomain d `elem` [Value, Lazy]
                                     , bindName d `Set.member` valueNames, isCtorDef d]
            isCtorDef d = maybe False (isUpper . fst) (T.uncons (bindName d)) && case defOf d of
              Lam _ _ -> True
              Record t _ -> t == bindName d
              _ -> False
            defOf d = wrapLambda (bindParams d) (bindBody d)
            deps = Map.fromList [(bindName d, Set.difference (Set.intersection valueNames (exprFreeVars (defOf d))) ctorNames)
                                | d <- ns, movable d, not (shared (bindName d)), not (clashes (bindName d))
                                , not (usesOwnOperator (defOf d))]
            -- (code using an operator the module extends stays in it, where
            -- the operator means the module's)
            modOps = definedOperators ns
            usesOwnOperator e = not (Set.null modOps) && hasOp e
              where hasOp x = case x of
                      BinOp op l r -> op `Set.member` modOps || hasOp l || hasOp r
                      _ -> any hasOp (exprChildren x)
            -- the movable bindings all of whose module dependencies move too
            settle cand =
              let cand' = Set.filter (\n -> maybe False (`Set.isSubsetOf` cand) (Map.lookup n deps)) cand
              in if cand' == cand then cand else settle cand'
            moved = settle (Map.keysSet deps)
            -- (_S<n>_M_: hidden like the prelude's copies, but not taken
            -- for the prelude's own definitions, which _S<n>_ names are
            -- by the optimizer and the builtin folding)
            prefix = "_S" <> T.pack (show (modHash (bindName m) ns)) <> "_M_"
            ren n = prefix <> n
            -- in moved code: siblings by their new names, constructors
            -- through the module
            -- constructors are copied (a copy builds the same records: the
            -- tag is in the definition), and stay in the module as they are
            ctorBs = [ Binding (bindDomain d) (ren (bindName d)) [] (defOf d) (bindPos d)
                     | d <- ns, bindDomain d `elem` [Value, Lazy], bindName d `Set.member` ctorNames ]
            outside n = Name (ren n)
            hoistedBs = [ Binding (bindDomain d) (ren (bindName d)) []
                            (primOperatorsOutside (Set.difference extended modOps) (renameFree outside (Set.union moved ctorNames) (defOf d))) (bindPos d)
                        | d <- ns, bindDomain d `elem` [Value, Lazy], bindName d `Set.member` moved ]
            -- annotations (effects, docs, types) go with the moved binding
            -- too, and stay on the module's name; a type naming one of the
            -- module's own types is only checked there
            -- (only the module's own: the prelude's annotations of its
            -- builtins, readLine :~ [console], are in ns too)
            srcOf = Map.fromList [ (bindName d, fmap srcFile (bindPos d)) | d <- ns, bindDomain d `elem` [Value, Lazy] ]
            ownAnnot d = case (bindPos d, Map.lookup (bindName d) srcOf) of
              (Just p, Just (Just f)) -> srcFile p == f
              _ -> True
            -- (moved out of a module reduced when it was loaded, a
            -- function is still reduced: only its names change)
            reducedBs = [ Binding Doc (ren (bindName d)) [] (StringLit reducedMarkerName) Nothing
                        | any isReducedMarker ns, d <- ns, bindDomain d `elem` [Value, Lazy], bindName d `Set.member` moved ]
            annotBs = [ d { bindName = ren (bindName d) }
                      | d <- ns, bindDomain d `notElem` [Value, Lazy], bindName d `Set.member` moved, ownAnnot d
                      , bindDomain d /= Type || Set.null (Set.intersection ctorNames (exprAllVars (bindBody d))) ]
            inner d
              | bindDomain d `elem` [Value, Lazy], bindName d `Set.member` moved =
                  d { bindParams = [], bindBody = Name (ren (bindName d)) }
              | bindDomain d `elem` [Value, Lazy] =
                  d { bindBody = renameFree (Name . ren) (Set.difference moved (Set.fromList (bindParams d))) (bindBody d) }
              | otherwise = d
        in if Set.null moved then ([], m)
           -- (what is left of the module is no longer as its loading
           -- reduced it: its functions are reached by their new names, and
           -- it is reduced again with them)
           else (ctorBs ++ hoistedBs ++ annotBs ++ reducedBs, m { bindBody = Namespace (map inner ns) })
      _ -> ([], m)

    -- by content, not name: a module imported in several places (std/string
    -- by many modules) is the same code, hoisted once
    -- (a module loaded from a file or URL is named for it: one loaded
    -- once, its code is that; the code shown in full costs seconds for
    -- a large one)
    modHash _ ns
      | (from:_) <- [ f | d <- ns, isReducedMarker d, StringLit f <- [bindBody d], not (T.null f) ] =
          abs (textHash ("module " <> from))
    modHash _ ns = abs (textHash (T.pack (show [ (bindDomain d, bindName d, bindParams d, bindBody d) | d <- map stripPos ns ])))
    stripPos d = d { bindPos = Nothing }
    textHash t = T.foldl' (\h c -> h * 31 + ord c) (7 :: Int) t

-- | Replace the free occurrences of the given names (respecting every
-- binder: lambda and binding parameters, With and namespace bindings,
-- match patterns; record fields do not bind)
renameFree :: (Text -> Expr) -> Set.Set Text -> Expr -> Expr
renameFree ren names0 = go names0
  where
    go ns e | Set.null ns = e
    go ns e = case e of
      Name n | n `Set.member` ns -> ren n
      App f x -> App (go ns f) (go ns x)
      BinOp op l r -> BinOp op (go ns l) (go ns r)
      Lam p b -> Lam p (go (Set.delete (lamParamName p) (Set.delete p ns)) b)
      Record t bs -> Record t (map (goB ns) bs)
      Namespace bs -> let ns' = Set.difference ns (Set.fromList (map bindName bs))
                      in Namespace (map (goB ns') bs)
      With b bs -> let ns' = Set.difference ns (Set.fromList (map bindName bs))
                   in With (go ns' b) (map (goB ns') bs)
      FieldAccess x f -> FieldAccess (go ns x) f
      Case sc alts -> Case (go ns sc) (map (goAlt ns) alts)
      Thunk x -> Thunk (go ns x)
      ListLit xs -> ListLit (map (go ns) xs)
      Quote x -> Quote (go ns x)
      Splice x -> Splice (go ns x)
      _ -> e
    goB ns b = b { bindBody = go (Set.difference ns (Set.fromList (bindParams b))) (bindBody b) }
    goAlt ns (Alt p g b) = let ns' = Set.difference ns (patVars p)
                           in Alt p (fmap (go ns') g) (go ns' b)

-- | Rename namespace-internal Name references in an expression.
-- Only renames Name nodes where the name is in nsNames.
-- Respects lambda parameter shadowing.
renameNsRefs :: (Text -> Text) -> Set.Set Text -> Expr -> Expr
renameNsRefs ren nsNames = go
  where
    go (Name n)
      | n `Set.member` nsNames = Name (ren n)
      | otherwise = Name n
    go (App f x) = App (go f) (go x)
    go (BinOp op l r) =
      -- Don't rename BinOp operators — they must match reduceBinOp/codegen
      BinOp op (go l) (go r)
    go (Lam p b) =
      -- If param shadows a namespace name, don't rename in the body
      let pn = lamParamName p
          nsNames' = Set.delete pn nsNames
      in if Set.null nsNames' then Lam p b  -- nothing left to rename
         else Lam p (renameNsRefs ren nsNames' b)
    go (Record tag bs) = Record tag (map goB bs)
    go (Namespace bs) = Namespace (map goB bs)
    go (FieldAccess e f) = FieldAccess (go e) f
    go (Case s alts) = Case (go s) (map goAlt alts)
    go (With e bs) = With (go e) (map goB bs)
    go (Thunk e) = Thunk (go e)
    go (ListLit es) = ListLit (map go es)
    go (Quote e) = Quote (go e)
    go (Splice e) = Splice (go e)
    go e = e  -- IntLit, FloatLit, SizedInt, SizedFloat, StringLit, Builtin, CFunction, Import, Error

    goB b = b { bindBody = go (bindBody b)
              , bindParams = bindParams b }

    goAlt (Alt p g body) =
      -- Remove pattern-bound variables from rename set
      let pvs = patVars p
          nsNames' = Set.difference nsNames pvs
      in if Set.null nsNames' then Alt p g body
         else Alt p (fmap (renameNsRefs ren nsNames') g)
                     (renameNsRefs ren nsNames' body)

-- | Expand union declarations
expandUnion :: Binding -> [Binding]
expandUnion b = case bindBody b of
  Namespace ctors
    | all (\c -> let n = bindName c in not (T.null n) && isUpper (T.head n)) ctors ->
      b : ctors
  _ -> [b]

-- | Merge open function definitions (later defs extend earlier match clauses)
mergeOpenDefs :: [Binding] -> [Binding]
mergeOpenDefs [] = []
mergeOpenDefs bindings =
  let -- Map from names to bodies for resolving aliases
      bodyMap = Map.fromList [(bindName b, wrapLambda (bindParams b) (bindBody b))
                             | b <- bindings]
      (_, result) = foldl (merge bodyMap) (Map.empty, []) bindings
  in reverse result
  where
    merge bodyMap (seen, acc) b =
      let name = bindName b
      in case Map.lookup name seen of
        -- (the first extension of a builtin operator extends the primitive)
        Nothing | name `elem` openOperators
                , Just body' <- chainOpen (wrapLambda (bindParams b) (bindBody b)) (primOperator name) ->
          let b1 = b { bindBody = body', bindParams = [] }
          in (Map.insert name b1 seen, b1 : acc)
        Nothing -> (Map.insert name b seen, b : acc)
        Just old ->
          let oldBody = resolveAlias bodyMap (wrapLambda (bindParams old) (bindBody old))
              newBody = wrapLambda (bindParams b) (bindBody b)
              merged = case chainOpen newBody oldBody of
                Just body' -> b { bindBody = body', bindParams = [] }
                Nothing    -> b
          in (Map.insert name merged seen,
              map (\x -> if bindName x == name then merged else x) acc)
    -- Follow Name aliases to find the real body (for open function chaining)
    resolveAlias bodyMap (Name n) = case Map.lookup n bodyMap of
      Just body -> resolveAlias bodyMap body
      Nothing   -> Name n
    resolveAlias _ e = e

-- | The builtin operators a program can extend, as open functions: an
-- extension (a match without a catch-all) falls back to the primitive
openOperators :: [Text]
openOperators = ["+", "-", "*", "/", "%", "**", "==", "/=", "<", ">", "<=", ">="]

-- | The builtin operator a name binds: the operator, or a copy of it
-- renamed apart from another binding of it (+0)
operatorOf :: Text -> Maybe Text
operatorOf n = let b = T.dropWhileEnd isDigit n in if b `elem` openOperators then Just b else Nothing

-- | The primitive operator, as a function. Its calls are Builtin
-- applications, not BinOp: a BinOp is looked up in scope again (it would
-- reach the extension), and these become BinOp only after reduction.
primOperator :: Text -> Expr
primOperator op = Lam "_a" (Lam "_b" (App (App (Builtin op) (Name "_a")) (Name "_b")))

-- | _opOr op (op's definition) a b: the primitive op of a and b when both
-- are numbers, otherwise the definition's call. (For an extension that
-- numbers fall through: see numbersFallThrough.)
opOr :: Text -> Expr -> Expr -> Expr
opOr op l r = App (App (App (App (Builtin "_opOr") (StringLit op)) (Name op)) l) r

-- | Whether a definition of operator op gives the primitive for any two
-- numbers: each of its matches, on a parameter, has only constructor
-- patterns (not True or False, which match 1 and 0) without guards, and
-- falls back to the primitive or to another such match
numbersFallThrough :: Text -> Expr -> Bool
numbersFallThrough op v = case v of
  Lam a (Lam b body) -> go [a, b] body
  _ -> False
  where
    go ps e = case e of
      Case (Name s) alts | s `elem` ps, not (null alts) ->
        let (tagged, rest) = splitAt (length alts - 1) alts
        in all ctorAlt tagged && all (\(Alt p g b) -> fallback p g && go ps b) rest
      App (App (Builtin o) (Name x)) (Name y) -> o == op && [x, y] == ps
      _ -> False
    ctorAlt (Alt p g _) = g == Nothing && case p of
      PRec t _ -> t `notElem` ["True", "False"]
      _ -> False
    fallback p g = g == Nothing && case p of
      PWild -> True
      _ -> False

-- | The uses of operator op in e as calls of its definition (op a b), or
-- with checked, when numbers fall through it, as opOr's
operatorCalls :: Text -> Bool -> Expr -> Expr
operatorCalls op checked = go
  where
    go e = case e of
      BinOp o l r | o == op ->
        if checked then opOr op (go l) (go r) else App (App (Name op) (go l)) (go r)
      -- (a lambda or let that binds the name means its own)
      Lam p _ | p == op -> e
      _ -> mapChildren go e

-- | Code moved out of its namespace to the top level (a spread import's
-- functions, the prelude's, a hoisted module's) keeps the operators it
-- was written with: the given operators, which the program extends and
-- the namespace does not, are the primitives there.
-- (primOperatorsToBinOps turns the primitives left back into operators.)
primOperatorsOutside :: Set.Set Text -> Expr -> Expr
primOperatorsOutside ops0 e0 = if Set.null ops0 then e0 else go ops0 e0
  where
    go ops e = case e of
      BinOp op l r | op `Set.member` ops ->
        App (App (Builtin op) (go ops l)) (go ops r)
      -- (an operator defined in the code itself means that one)
      With _ bs -> mapChildren (go (Set.difference ops (opsOf bs))) e
      Namespace bs -> mapChildren (go (Set.difference ops (opsOf bs))) e
      _ -> mapChildren (go ops) e
    opsOf bs = Set.fromList [bindName b | b <- bs, bindName b `elem` openOperators]

-- | The open operators a namespace's bindings define as more than their
-- primitives (directly, or by an alias of a binding that is the primitive,
-- as a spread prelude's are)
definedOperators :: [Binding] -> Set.Set Text
definedOperators bs = Set.fromList
  [ bindName b | b <- bs, bindName b `elem` openOperators
  , bindDomain b `elem` [Value, Lazy], not (prim (bindBody b)) ]
  where
    top = Map.fromList [ (bindName b, bindBody b) | b <- bs, bindDomain b `elem` [Value, Lazy] ]
    prim e = case e of
      Builtin _ -> True
      Name a | Just (Builtin _) <- Map.lookup a top -> True
      _ -> False

-- | Builtin operator applications (primOperator's) back to BinOp, once a
-- program is reduced
primOperatorsToBinOps :: Expr -> Expr
primOperatorsToBinOps = go
  where
    go e = case e of
      App (App (Builtin op) l) r | op `elem` openOperators -> BinOp op (go l) (go r)
      _ -> mapChildren go e

-- | Open function chaining: a redefined *function* whose match has no
-- catch-all extends the earlier definition.  Plain values never chain: a
-- block-local `x = y -> ...` that happens to share a name with an outer
-- binding (as generated names like `val0` often do) is a new value, and
-- chaining it made the old value its "fallback" -- which could even
-- reintroduce the definition itself and reduce forever.
chainOpen :: Expr -> Expr -> Maybe Expr
chainOpen new@(Lam _ _) old = chainBodies new old
chainOpen _ _ = Nothing

chainBodies :: Expr -> Expr -> Maybe Expr
chainBodies new old = case (new, old) of
  (Lam p1 inner1, Lam p2 inner2)
    | p1 == p2  -> Lam p1 <$> chainBodies inner1 inner2
    | otherwise -> Lam p1 <$> chainBodies inner1 (substExpr p2 (Name p1) inner2)
  -- Old is not a Lam (e.g. Builtin alias): it is a function, so the body
  -- it falls back to is old applied to the parameter
  (Lam p1 inner1, _) -> Lam p1 <$> chainBodies inner1 (App old (Name (lamParamName p1)))
  -- (alternatives join only when both match the same value: an extension
  -- matching b, over a definition matching a, falls back to the whole of
  -- the old match)
  (Case scrut newAlts, Case oldScrut oldAlts)
    | not (hasWildcard newAlts), scrut == oldScrut ->
      Just $ Case scrut (newAlts ++ oldAlts)
  -- old is the earlier definition's body (any expression): the fallback
  (Case scrut newAlts, _)
    | not (hasWildcard newAlts) ->
      Just $ Case scrut (newAlts ++ [Alt PWild Nothing old])
  _ -> Nothing
  where
    hasWildcard [] = False
    hasWildcard as = case altPat (last as) of
      PWild  -> True
      PVar _ -> True
      _      -> False

-- ── Free variables ────────────────────────────────────────────────

-- | An expression's free variables. A function's or block's are
-- remembered (by the expression in memory): the reducer asks again for the
-- same values, as it puts them in scope, orders a block's bindings and
-- checks them.
exprFreeVars :: Expr -> Set.Set Text
exprFreeVars e = case e of
  Lam _ _ -> memoFreeVars e
  With _ _ -> memoFreeVars e
  Namespace _ -> memoFreeVars e
  _ -> freeVars e

memoFreeVars :: Expr -> Set.Set Text
memoFreeVars = memoOn freeVarsMemo 2000 freeVars

{-# NOINLINE freeVarsMemo #-}
freeVarsMemo :: IORef (Memo (Set.Set Text))
freeVarsMemo = unsafePerformIO (newIORef (0, IntMap.empty))

-- | What a function of expressions gave, by the expression in memory: up
-- to so many, then forgotten (the RTS's table of stable names, which every
-- collection scans, holds one for each)
type Memo a = (Int, IntMap.IntMap [(StableName Expr, a)])

{-# NOINLINE memoOn #-}
memoOn :: IORef (Memo a) -> Int -> (Expr -> a) -> Expr -> a
memoOn ref limit f e = unsafePerformIO $ do
  sn <- makeStableName e
  let h = hashStableName sn
  (_, memo) <- readIORef ref
  case [ r | (sn', r) <- IntMap.findWithDefault [] h memo, eqStableName sn sn' ] of
    r : _ -> pure r
    [] -> do
      let r = f e
      r `seq` atomicModifyIORef' ref (\(n, m) ->
        if n >= limit then ((1, IntMap.singleton h [(sn, r)]), ())
        else ((n + 1, IntMap.insertWith (++) h [(sn, r)] m), ()))
      pure r

freeVars :: Expr -> Set.Set Text
freeVars (IntLit _)      = Set.empty
freeVars (FloatLit _)    = Set.empty
freeVars (SizedInt {})   = Set.empty
freeVars (SizedFloat {}) = Set.empty
freeVars (StringLit _)   = Set.empty
freeVars (Name n)        = Set.singleton n
freeVars (BinOp _ l r)   = Set.union (freeVars l) (freeVars r)
freeVars (App f x)       = Set.union (freeVars f) (freeVars x)
freeVars (Lam p b)       = Set.delete (lamParamName p) (Set.delete p (freeVars b))
freeVars (Record _ bs)   = Set.unions (map bindingFreeVars bs)
freeVars (FieldAccess e _) = freeVars e
freeVars (Namespace bs)  = Set.difference (bindingsFreeVars bs) (Set.fromList (map bindName bs))
freeVars (Case s alts)   = Set.union (freeVars s) (Set.unions (map altFreeVars alts))
freeVars (Thunk e)       = freeVars e
freeVars (ListLit es)    = Set.unions (map freeVars es)
freeVars (With e bs)     = let defined = Set.fromList (map bindName bs)
                               in Set.union (bindingsFreeVars bs) (Set.difference (freeVars e) defined)
freeVars (Import _)      = Set.empty
freeVars (Quote e)       = freeVars e
freeVars (Splice e)      = freeVars e
freeVars (CFunction {})  = Set.empty
freeVars (Builtin _)     = Set.empty
freeVars (Error _)       = Set.empty

-- | All variable names in an expression, both free and bound (lambda params,
-- With binding names, case pattern vars).  Used to compute a safe 'allNames'
-- set for 'freshName' so that alpha-renaming never picks a name that collides
-- with a binder inside the body.
exprAllVars :: Expr -> Set.Set Text
exprAllVars = go
  where
    go (Name n)          = Set.singleton n
    go (IntLit _)        = Set.empty
    go (FloatLit _)      = Set.empty
    go (SizedInt {})     = Set.empty
    go (SizedFloat {})   = Set.empty
    go (StringLit _)     = Set.empty
    go (BinOp _ l r)     = Set.union (go l) (go r)
    go (App f x)         = Set.union (go f) (go x)
    go (Lam p b)         = Set.insert (lamParamName p) (Set.insert p (go b))
    go (Record _ bs)     = Set.unions [Set.insert (bindName b) (go (bindBody b)) | b <- bs]
    go (FieldAccess e _) = go e
    go (Namespace bs)    = Set.unions [Set.insert (bindName b) (go (bindBody b)) | b <- bs]
    go (Case s alts)     = Set.union (go s)
                             (Set.unions [Set.union (patVars p) (Set.union (go body)
                                           (maybe Set.empty go g))
                                         | Alt p g body <- alts])
    go (Thunk e)         = go e
    go (ListLit es)      = Set.unions (map go es)
    go (With e bs)       = Set.union (go e)
                             (Set.unions [Set.insert (bindName b) (go (bindBody b)) | b <- bs])
    go (Import _)        = Set.empty
    go (Quote e)         = go e
    go (Splice e)        = go e
    go (CFunction {})    = Set.empty
    go (Builtin _)       = Set.empty
    go (Error _)         = Set.empty

bindingFreeVars :: Binding -> Set.Set Text
bindingFreeVars b =
  let bodyFVs = exprFreeVars (bindBody b)
      -- Include both raw and stripped param names so quoted params (#t) also
      -- remove their bare splice name (t) from the free variable set.
      paramSet = Set.fromList (bindParams b ++ map lamParamName (bindParams b))
  in Set.difference bodyFVs paramSet

bindingsFreeVars :: [Binding] -> Set.Set Text
bindingsFreeVars bs =
  let defined = Set.fromList (map bindName bs)
      -- Only value/lazy bindings contribute runtime free variables.
      -- Type/trait annotations use type variables (a, b, c) that are
      -- not runtime dependencies and must not pollute the free-var set.
      runtimeBs = [b | b <- bs, bindDomain b `elem` [Value, Lazy]]
      allFvs = Set.unions (map bindingFreeVars runtimeBs)
  in Set.difference allFvs defined

altFreeVars :: Alt -> Set.Set Text
altFreeVars (Alt pat mGuard body) =
  let pvs = patVars pat
      bodyFvs = exprFreeVars body
      guardFvs = maybe Set.empty exprFreeVars mGuard
  in Set.difference (Set.union bodyFvs guardFvs) pvs

patVars :: Pat -> Set.Set Text
patVars PWild        = Set.empty
patVars (PVar v)     = Set.singleton v
patVars (PLit _)     = Set.empty
patVars (PRec _ fs)  = Set.unions [patVars p | (_, p) <- fs]
patVars (PList ps mr) = Set.unions (map patVars ps) `Set.union` maybe Set.empty Set.singleton mr

-- | Substitute a variable name in a pattern (alpha-rename a bound variable).
substPat :: Text -> Text -> Pat -> Pat
substPat old new = go
  where
    go (PVar v)     = PVar (if v == old then new else v)
    go (PRec t fs)  = PRec t [(f, go p) | (f, p) <- fs]
    go (PList ps mr) = PList (map go ps) (fmap (\v -> if v == old then new else v) mr)
    go p            = p  -- PWild, PLit unchanged

-- ── Substitution ──────────────────────────────────────────────────

substExpr :: Text -> Expr -> Expr -> Expr
substExpr var replacement = go
  where
    -- Free variables of the replacement: a binder inside the target with
    -- one of these names would capture it, so such binders are renamed
    -- first (only where var actually occurs under them).
    repFVs = exprFreeVars replacement
    captures n = n `Set.member` repFVs
    -- A name not used in e, the replacement or var
    freshFor n e = freshName n (Set.insert var (Set.union repFVs (exprAllVars e)))
    occursIn e = var `Set.member` exprFreeVars e

    go (Name n) | n == var  = replacement
                | otherwise = Name n
    go (IntLit n)    = IntLit n
    go (FloatLit d)  = FloatLit d
    go e@(SizedInt {})  = e
    go e@(SizedFloat {}) = e
    go (StringLit s) = StringLit s
    go (BinOp op l r) = BinOp op (go l) (go r)
    go (App f x)     = App (go f) (go x)
    go (Lam p b)
      | p == var || pn == var = Lam p b  -- shadowed
      | captures pn && occursIn b =
          let f = freshFor pn b
              p' = if isQuotedParam p then "#" <> f else f
          in Lam p' (go (substExpr pn (Name f) b))
      | otherwise = Lam p (go b)
      where pn = lamParamName p
    go (Record t bs)   = Record t (map goBind bs)
    go (FieldAccess e f) = FieldAccess (go e) f
    go (Namespace bs)  = Namespace (map goBind bs)
    go (Case s alts)   = Case (go s) (map goAlt alts)
    go (Thunk e)       = Thunk (go e)
    go (ListLit es)    = ListLit (map go es)
    go w@(With e bs)
      -- var is shadowed by a With binding: in the body and in every
      -- binding, since a block's bindings are recursive (a binding that
      -- uses the outer one, x = x + 1, was renamed by the parser)
      | var `Set.member` letNames = w
      | not (Set.null clash) && occursIn w =
          let renames = [ (n, freshFor n w) | n <- Set.toList clash ]
              ren x = foldl (\acc (old, new) -> substExpr old (Name new) acc) x renames
              newName n = maybe n id (lookup n renames)
          in go (With (ren e) [ b { bindName = newName (bindName b), bindBody = ren (bindBody b) } | b <- bs ])
      | otherwise                = With (go e) (map goBind bs)
      where letNames = Set.fromList (map bindName bs)
            clash = Set.filter captures letNames
    go e@(Import _)    = e
    go (Quote e)       = Quote (go e)
    go (Splice e)      = Splice (go e)
    go e@(CFunction {}) = e
    go e@(Builtin _)    = e
    go e@(Error _)     = e

    goBind b
      | var `elem` bindParams b = b  -- shadowed by the binding's own parameters
      | otherwise = b { bindBody = go (bindBody b) }

    goAlt alt@(Alt p g body)
      | var `Set.member` pvs = alt  -- shadowed by pattern
      | not (Set.null clash) && (occursIn body || maybe False occursIn g) =
          let renames = [ (n, freshName n (Set.unions [Set.singleton var, repFVs, exprAllVars body, maybe Set.empty exprAllVars g, pvs])) | n <- Set.toList clash ]
              ren x = foldl (\acc (old, new) -> substExpr old (Name new) acc) x renames
              p' = foldl (\acc (old, new) -> substPat old new acc) p renames
          in goAlt (Alt p' (fmap ren g) (ren body))
      | otherwise = Alt p (fmap go g) (go body)
      where pvs = patVars p
            clash = Set.filter captures pvs

-- | Generate a fresh name not in the given set
freshName :: Text -> Set.Set Text -> Text
freshName base used = freshNameAvoiding base (`Set.member` used)

-- | freshName, for names taken by a test
freshNameAvoiding :: Text -> (Text -> Bool) -> Text
freshNameAvoiding base taken = head [n | i <- [0::Int ..],
                                     let n = base <> T.pack (show i),
                                     not (taken n)]

-- ── Quote / Splice ──────────────────────────────────────────────

-- | Convert an expression to its AST record representation (without evaluating)
quoteExpr :: Expr -> Expr
quoteExpr (IntLit n)     = Record "Int" [mkBind "val" (IntLit n)]
quoteExpr (FloatLit f)   = Record "Float" [mkBind "val" (FloatLit f)]
quoteExpr (SizedInt n w s) = Record "SizedInt" [mkBind "val" (IntLit n),
                                                 mkBind "width" (IntLit w),
                                                 mkBind "signed" (IntLit (if s then 1 else 0))]
quoteExpr (SizedFloat d w) = Record "SizedFloat" [mkBind "val" (FloatLit d),
                                                    mkBind "width" (IntLit w)]
quoteExpr (StringLit s)  = Record "String" [mkBind "val" (StringLit s)]
quoteExpr (Name n)       = Record "Var" [mkBind "name" (StringLit n)]
quoteExpr (BinOp op l r) = Record "Op"
  [ mkBind "op" (StringLit op)
  , mkBind "left" (quoteExpr l)
  , mkBind "right" (quoteExpr r) ]
quoteExpr (App f x)      = Record "App"
  [ mkBind "fn" (quoteExpr f)
  , mkBind "arg" (quoteExpr x) ]
quoteExpr (Lam p b)      = Record "Lam"
  [ mkBind "param" (StringLit p)
  , mkBind "body" (quoteExpr b) ]
quoteExpr (Record t bs)  = Record "Rec"
  [ mkBind "tag" (StringLit t)
  , mkBind "fields" (listToCons [Record "" [mkBind "name" (StringLit (bindName b)),
                                            mkBind "val" (quoteExpr (bindBody b))] | b <- bs]) ]
quoteExpr (Case s alts)  = Record "Case"
  [ mkBind "scrutinee" (quoteExpr s)
  , mkBind "alts" (listToCons [quoteExpr (altBody a) | a <- alts])
  , mkBind "pats" (listToCons [quotePat (altPat a) | a <- alts])
  , mkBind "guards" (listToCons [maybe (Record "NoGuard" []) quoteExpr (altGuard a) | a <- alts]) ]
quoteExpr (ListLit es)   = Record "List"
  [ mkBind "items" (listToCons (map quoteExpr es)) ]
quoteExpr (Thunk e)      = Record "Thunk" [mkBind "body" (quoteExpr e)]
quoteExpr (FieldAccess e f) = Record "Access"
  [ mkBind "expr" (quoteExpr e)
  , mkBind "field" (StringLit f) ]
quoteExpr (With body bs) = Record "With"
  [ mkBind "body" (quoteExpr body)
  , mkBind "bindings" (listToCons [Record "" [mkBind "name" (StringLit (bindName b)),
                                              mkBind "val" (quoteExpr (bindBody b))] | b <- bs]) ]
quoteExpr (Namespace bs) = Record "Let"
  [ mkBind "bindings" (listToCons [Record "" [mkBind "name" (StringLit (bindName b)),
                                              mkBind "val" (quoteExpr (bindBody b))] | b <- bs]) ]
quoteExpr (Quote e)      = Record "Quote" [mkBind "body" (quoteExpr e)]
quoteExpr (Splice e)     = Record "Splice" [mkBind "body" (quoteExpr e)]
quoteExpr e@(CFunction {}) = Record "CFunc" [mkBind "val" e]
quoteExpr (Builtin name) = Record "Builtin" [mkBind "name" (StringLit name)]
quoteExpr (Error msg)    = Record "Error" [mkBind "msg" (StringLit msg)]
quoteExpr e              = Record "Unknown" [mkBind "val" e]

-- | Reify a pattern as an AST record (the inverse of splicePat)
quotePat :: Pat -> Expr
quotePat (PVar n)      = Record "PVar" [mkBind "name" (StringLit n)]
quotePat (PLit e)      = Record "PLit" [mkBind "val" (quoteExpr e)]
quotePat (PRec t fs)   = Record "PRec"
  [ mkBind "tag" (StringLit t)
  , mkBind "fields" (listToCons [Record "" [mkBind "name" (StringLit f), mkBind "pat" (quotePat fp)] | (f, fp) <- fs]) ]
quotePat (PList ps r)  = Record "PList"
  [ mkBind "items" (listToCons (map quotePat ps))
  , mkBind "rest" (StringLit (maybe "" id r)) ]
quotePat PWild         = Record "PWild" []

splicePat :: Expr -> Maybe Pat
splicePat (Record "PVar" bs) = do
  StringLit n <- fieldLookup "name" bs
  Just (PVar n)
splicePat (Record "PLit" bs) = PLit . spliceExpr <$> fieldLookup "val" bs
splicePat (Record "PRec" bs) = do
  StringLit t <- fieldLookup "tag" bs
  fsE <- fieldLookup "fields" bs >>= consToList
  fs <- mapM (\f -> case f of
                 Record _ fbs -> do
                   StringLit n <- fieldLookup "name" fbs
                   fp <- fieldLookup "pat" fbs >>= splicePat
                   Just (n, fp)
                 _ -> Nothing) fsE
  Just (PRec t fs)
splicePat (Record "PList" bs) = do
  ps <- fieldLookup "items" bs >>= consToList >>= mapM splicePat
  StringLit r <- fieldLookup "rest" bs
  Just (PList ps (if r == "" then Nothing else Just r))
splicePat (Record "PWild" _) = Just PWild
splicePat _ = Nothing

-- | Convert an AST record representation back to an expression
-- | Try to convert an AST record back to an expression (Maybe version)
spliceExprM :: Expr -> Maybe Expr
spliceExprM (Record "Int" bs)    = fieldLookup "val" bs
spliceExprM (Record "Float" bs)  = fieldLookup "val" bs
spliceExprM (Record "SizedInt" bs) = do
  IntLit val    <- fieldLookup "val" bs
  IntLit width  <- fieldLookup "width" bs
  IntLit signed <- fieldLookup "signed" bs
  Just (SizedInt val width (signed /= 0))
spliceExprM (Record "SizedFloat" bs) = do
  FloatLit val <- fieldLookup "val" bs
  IntLit width <- fieldLookup "width" bs
  Just (SizedFloat val width)
spliceExprM (Record "String" bs) = fieldLookup "val" bs
spliceExprM (Record "Var" bs)    = case fieldLookup "name" bs of
  Just (StringLit n) -> Just (Name n)
  _                  -> Nothing
spliceExprM (Record "Op" bs)     =
  case (fieldLookup "op" bs, fieldLookup "left" bs, fieldLookup "right" bs) of
    (Just (StringLit op), Just l, Just r) -> Just $ BinOp op (spliceExpr l) (spliceExpr r)
    _ -> Nothing
spliceExprM (Record "App" bs)    =
  case (fieldLookup "fn" bs, fieldLookup "arg" bs) of
    (Just f, Just x) -> Just $ App (spliceExpr f) (spliceExpr x)
    _ -> Nothing
spliceExprM (Record "Lam" bs)    =
  case (fieldLookup "param" bs, fieldLookup "body" bs) of
    (Just (StringLit p), Just b) -> Just $ Lam p (spliceExpr b)
    _ -> Nothing
spliceExprM (Record "Splice" bs) =
  case fieldLookup "body" bs of
    Just b -> Just $ Splice (spliceExpr b)
    _      -> Nothing
spliceExprM (Record "Thunk" bs) =
  case fieldLookup "body" bs of
    Just b -> Just $ Thunk (spliceExpr b)
    _      -> Nothing
spliceExprM (Record "Access" bs) =
  case (fieldLookup "expr" bs, fieldLookup "field" bs) of
    (Just e, Just (StringLit f)) -> Just $ FieldAccess (spliceExpr e) f
    _ -> Nothing
spliceExprM (Record "With" bs)   = do
  body   <- fieldLookup "body" bs
  fields <- fieldLookup "bindings" bs >>= spliceBindings
  Just (With (spliceExpr body) fields)
spliceExprM (Record "Let" bs)    = do
  fields <- fieldLookup "bindings" bs >>= spliceBindings
  Just (Namespace fields)
spliceExprM (Record "Quote" bs) =
  case fieldLookup "body" bs of
    Just b -> Just $ Quote (spliceExpr b)
    _      -> Nothing
spliceExprM (Record "List" bs) =
  case fieldLookup "items" bs of
    Just items -> case consToList items of
      Just es -> Just $ listToCons (map spliceExpr es)
      Nothing -> Just items
    _          -> Nothing
spliceExprM (Record "Rec" bs)  = do
  StringLit tag <- fieldLookup "tag" bs
  fields <- fieldLookup "fields" bs >>= spliceBindings
  Just (Record tag fields)
spliceExprM (Record "Case" bs) = do
  scrut <- fieldLookup "scrutinee" bs
  altsE <- fieldLookup "alts" bs
  es <- consToList altsE
  let n = length es
      pats = case fieldLookup "pats" bs >>= consToList >>= mapM splicePat of
        Just ps | length ps == n -> ps
        _ -> replicate n PWild
      guards = case fieldLookup "guards" bs >>= consToList of
        Just gs | length gs == n -> map spliceGuard gs
        _ -> replicate n Nothing
      spliceGuard (Record "NoGuard" _) = Nothing
      spliceGuard g = Just (spliceExpr g)
  Just $ Case (spliceExpr scrut) [Alt p g (spliceExpr e) | (p, g, e) <- zip3 pats guards es]
spliceExprM (Record "Builtin" bs) =
  case fieldLookup "name" bs of
    Just (StringLit n) -> Just (Builtin n)
    _                  -> Nothing
-- Opaque nodes quoteExpr carries unchanged
spliceExprM (Record "Unknown" bs) = fieldLookup "val" bs
spliceExprM (Record "CFunc" bs)   = fieldLookup "val" bs
spliceExprM (Record "Error" bs) =
  case fieldLookup "msg" bs of
    Just (StringLit msg) -> Just $ Error msg
    _                    -> Nothing
-- Raw values pass through
spliceExprM e@(IntLit _)    = Just e
spliceExprM e@(FloatLit _)  = Just e
spliceExprM e@(StringLit _) = Just e
spliceExprM e@(Name _)      = Just e
spliceExprM e@(ListLit _)   = Just e
spliceExprM _               = Nothing

-- | Convert binding records back to Binding list
spliceBindings :: Expr -> Maybe [Binding]
spliceBindings expr = case consToList expr of
  Just es -> mapM spliceField es
  Nothing -> Nothing
  where
    spliceField (Record _ bs) = do
      StringLit name <- fieldLookup "name" bs
      val <- fieldLookup "val" bs
      Just (mkBind name (spliceExpr val))
    spliceField _ = Nothing

-- | Convert an AST record back to an expression (infallible, for recursive use)
spliceExpr :: Expr -> Expr
spliceExpr e = case spliceExprM e of
  Just r  -> r
  Nothing -> e

-- | Look up a field by name in a record's bindings
fieldLookup :: Text -> [Binding] -> Maybe Expr
fieldLookup name bs = case [bindBody b | b <- bs, bindName b == name] of
  (v:_) -> Just v
  []    -> Nothing

-- ══════════════════════════════════════════════════════════════════
-- ── Type domain: checking :: annotations within the unified reducer
-- ══════════════════════════════════════════════════════════════════

-- | Internal type representation for checking
data MiType
  = TInt | TFloat | TStr
  | TSizedInt !Int !Bool   -- bit width, isSigned
  | TSizedFloat !Int       -- bit width
  | TFun MiType MiType
  | TRecord Text [(Text, MiType)]
  | TUnion Text [Text]
  | TVar Text
  | TAny
  | TOverload [MiType]  -- multiple valid type annotations (additive ::)
  deriving (Show, Eq)

type TypeEnv = Map.Map Text MiType

-- | Pretty-print a type for error messages
prettyType :: MiType -> Text
prettyType TInt     = "Int"
prettyType TFloat   = "Float"
prettyType TStr     = "Str"
prettyType (TSizedInt 64 True)  = "Int"
prettyType (TSizedInt 64 False) = "UInt"
prettyType (TSizedFloat 64) = "Float"
prettyType (TSizedInt w True)  = "Int' " <> T.pack (show w)
prettyType (TSizedInt w False) = "UInt' " <> T.pack (show w)
prettyType (TSizedFloat w) = "Float' " <> T.pack (show w)
prettyType (TVar v) = v
prettyType TAny     = "?"
prettyType (TFun a b) = prettyType a <> " : " <> prettyType b
prettyType (TUnion name _) = name
prettyType (TOverload ts) = T.intercalate " | " (map prettyType ts)
prettyType (TRecord tag fields) =
  let t = if T.null tag then "" else tag <> " "
      fs = T.intercalate "; " [n <> " = " <> prettyType ty | (n, ty) <- fields]
  in t <> "{" <> fs <> "}"

-- | Check if a type variable occurs in a type (for occurs check)
occursIn :: Text -> MiType -> Bool
occursIn v (TVar v')       = False  -- TVar-to-TVar is just aliasing, not recursive
occursIn v (TFun a b)      = occursInAny v a || occursInAny v b
occursIn v (TRecord _ fs)  = any (occursInAny v . snd) fs
occursIn v (TOverload ts)  = any (occursIn v) ts
occursIn _ _               = False

-- Helper that includes TVar matches (for sub-expression checking)
occursInAny :: Text -> MiType -> Bool
occursInAny v (TVar v')       = v == v'
occursInAny v (TFun a b)      = occursInAny v a || occursInAny v b
occursInAny v (TRecord _ fs)  = any (occursInAny v . snd) fs
occursInAny v (TOverload ts)  = any (occursInAny v) ts
occursInAny _ _               = False

-- | Built-in type environment for native functions
-- | The prelude's signatures for builtins implemented in C (toInt ::
-- a : Maybe, float :: Int : Float, ...): their calls stay calls of the
-- builtin, so these are what the checker knows of their results
preludeBuiltinTypes :: TypeEnv
preludeBuiltinTypes = Map.map one (Map.fromListWith (flip (++))
  [ (bindName b, [exprToType unions (bindBody b)])
  | b <- preludeBindings, bindDomain b == Type, bindName b `Set.member` builtinNames ])
  where one [t] = t
        one ts = TOverload ts
        unions = Map.fromList [ ("Maybe", TUnion "Maybe" ["Nothing", "Just"])
                              , ("List", TUnion "List" ["Nil", "Cons"]) ]

builtinTypeEnv :: TypeEnv
builtinTypeEnv = Map.union builtinTypeEnv0 preludeBuiltinTypes

builtinTypeEnv0 :: TypeEnv
builtinTypeEnv0 = Map.fromList
  [ ("len",        TFun TAny TInt)
  , ("slice",      TFun TAny (TFun TInt (TFun TInt TAny)))
  , ("fields",     TFun TAny (TUnion "List" ["Nil", "Cons"]))
  , ("fieldNames", TFun TAny (TUnion "List" ["Nil", "Cons"]))
  , ("tag",        TFun TAny TStr)
  , ("typeOf",     TFun TAny TStr)
  , ("pointerType", TFun TAny TStr)
  , ("getField",   TFun TAny (TFun TStr TAny))
  , ("setField",   TFun TAny (TFun TStr (TFun TAny TAny)))
  ]

-- | Convert a type annotation expression to MiType
exprToType :: TypeEnv -> Expr -> MiType
exprToType _ (Name "Num")   = TInt
exprToType _ (Name "Int")   = TSizedInt 64 True
exprToType _ (Name "UInt")  = TSizedInt 64 False
exprToType _ (Name "Str")   = TStr
exprToType _ (Name "Float") = TSizedFloat 64
exprToType _ (Name "Byte")  = TSizedInt 8 False
exprToType _ (Name "String") = TStr
exprToType env (Name n)
  | not (T.null n) && isLower' (T.head n) = TVar n
  | otherwise = Map.findWithDefault TAny n env
  where isLower' c = c >= 'a' && c <= 'z'
exprToType env (BinOp ":" l r) = TFun (exprToType env l) (exprToType env r)
exprToType env (Record tag fields) =
  TRecord tag [(bindName b, exprToType env (bindBody b)) | b <- fields]
exprToType env (Namespace bindings) =
  TRecord "" [(bindName b, exprToType env (bindBody b)) | b <- bindings]
exprToType env (With (Name tag) fields)
  | not (T.null tag) && isUpper (T.head tag) =
    TRecord tag [(bindName b, exprToType env (bindBody b)) | b <- fields]
exprToType env (With body bs) =
  let env' = foldl (\acc b -> Map.insert (bindName b) (exprToType acc (bindBody b)) acc) env bs
  in exprToType env' body
exprToType _ (App (Name "Int'") (IntLit n))   = TSizedInt (fromInteger n) True
exprToType _ (App (Name "UInt'") (IntLit n))  = TSizedInt (fromInteger n) False
exprToType _ (App (Name "Float'") (IntLit n)) = TSizedFloat (fromInteger n)
exprToType env (App f x) =
  case exprToType env f of
    TFun _ ret -> ret
    _          -> TAny
exprToType _ (Lam _ _) = TAny
exprToType _ _ = TAny

-- | Detect if a binding is a union declaration
detectUnion :: Binding -> Maybe (Text, [(Text, Int)])
detectUnion b = case bindBody b of
  Namespace ctors
    | not (null ctors)
    , all (\c -> let n = bindName c in not (T.null n) && isUpper (T.head n)) ctors ->
      Just (bindName b, [(bindName c, length (bindParams c)) | c <- ctors])
  _ -> Nothing

-- | Build a TypeEnv from annotations and bindings.
-- Prelude operator annotations are included for operand checking.
-- But prelude annotations for names redefined by user code are skipped.
collectTypeEnv :: Env -> [Binding] -> TypeEnv
collectTypeEnv _env bindings =
  let -- User value bindings: names redefined in non-prelude source
      -- (a builtin's binding has no position: it is not the user's)
      userValues = Set.fromList [bindName b
                                | b <- bindings
                                , bindDomain b == Value || bindDomain b == Lazy
                                , Just pos <- [bindPos b], not (isPreludePos (Just pos))]
      -- All annotations, tagged with whether they're from prelude
      allAnnots = [(bindName b, bindBody b, isPreludePos (bindPos b))
                  | b <- bindings, bindDomain b == Type]
      -- Group annotations by name, accumulating all exprs
      annotMap = Map.fromListWith (++) [(n, [(e, fromPrelude)]) | (n, e, fromPrelude) <- allAnnots]
  in foldl (go userValues annotMap) builtinTypeEnv bindings
  where
    -- (only a value's body says what type the name has: a `::`, `:~`, `:?`
    -- or `:!` body read as an expression would be a list or a string)
    go userValues annotMap tenv b
      | bindDomain b /= Type && bindDomain b /= Value && bindDomain b /= Lazy = tenv
    go userValues annotMap tenv b =
      case Map.lookup (bindName b) annotMap of
        -- (a signature the user's value replaces: its body is a type)
        Just pairs | all snd pairs, Set.member (bindName b) userValues
                   , bindDomain b == Type -> tenv
        -- Skip prelude annotations when user has redefined the name (and
        -- the builtin's type: the name is the user's value now)
        Just pairs | all snd pairs, Set.member (bindName b) userValues ->
          inferOrDetect (Map.delete (bindName b) tenv) b
        Just pairs ->
          let types = [exprToType tenv e | (e, _) <- pairs]
          in case types of
               [t] -> Map.insert (bindName b) t tenv
               ts  -> Map.insert (bindName b) (TOverload ts) tenv
        Nothing -> inferOrDetect tenv b
    inferOrDetect tenv b =
      case detectUnion b of
        Just (uname, ctors) ->
          let tags = map fst ctors
              utype = TUnion uname tags
              tenv' = Map.insert uname utype tenv
              ctorType (tag, 0) = TRecord tag []
              ctorType (tag, n) = foldr (\_ t -> TFun TAny t) (TRecord tag []) [1..n]
          in foldl (\e ct -> Map.insert (fst ct) (ctorType ct) e) tenv' ctors
        Nothing ->
          let bodyTy = inferExpr tenv b
          in case bodyTy of
               TAny -> tenv
               _    -> Map.insert (bindName b) bodyTy tenv

-- | Infer the type of a binding's body (with params wrapped as function types)
inferExpr :: TypeEnv -> Binding -> MiType
inferExpr tenv b =
  let params = bindParams b
      -- Infer parameter types from how they're used in the body
      paramTys = map (inferParamFromBody tenv (bindBody b)) params
      tenv' = foldl (\e (p, ty) -> Map.insert p ty e) tenv (zip params paramTys)
      bodyTy = inferExprE tenv' (bindBody b)
  in foldr (\ty acc -> TFun ty acc) bodyTy paramTys

-- | Infer a parameter's type from its usage in the function body.
-- Looks at BinOp operand positions and App argument positions to find
-- constraints. For example, in `2 * x`, x is constrained to Int.
inferParamFromBody :: TypeEnv -> Expr -> Text -> MiType
inferParamFromBody tenv body param = findConstraint body
  where
    findConstraint (BinOp op l r)
      | isArithOp op || isCmpOp op =
        case (isParam l, isParam r) of
          (True, False) -> constrainType (inferExprE tenv r)
          (False, True) -> constrainType (inferExprE tenv l)
          _             -> merge (findConstraint l) (findConstraint r)
      | otherwise = merge (findConstraint l) (findConstraint r)
    findConstraint (App f x)
      | isParam x =
        case inferExprE tenv f of
          TFun argTy _ | argTy /= TAny -> argTy
          _ -> findConstraint f
      | otherwise = merge (findConstraint f) (findConstraint x)
    findConstraint (Lam lp e)
      | lp == param = TAny  -- nested lambda shadows the param
      | otherwise = findConstraint e
    findConstraint (Case _ alts) =
      foldl (\acc (Alt _ _ b) -> merge acc (findConstraint b)) TAny alts
    findConstraint (With e bs) =
      merge (findConstraint e)
            (foldl (\acc b -> merge acc (findConstraint (bindBody b))) TAny bs)
    findConstraint _ = TAny

    isParam (Name n) = n == param
    isParam _        = False

    isArithOp op = op `elem` ["+", "-", "*", "/", "%", "**"]
    isCmpOp op   = op `elem` ["==", "/=", "<", ">", "<=", ">="]

    constrainType TInt   = TInt
    constrainType TFloat = TFloat
    constrainType TStr   = TStr
    constrainType _      = TAny

    merge TAny t = t
    merge t    _ = t

-- | Infer the type of an expression
inferExprE :: TypeEnv -> Expr -> MiType
inferExprE _ (IntLit _)        = TInt
inferExprE _ (FloatLit _)      = TFloat
inferExprE _ (SizedInt _ w s)  = TSizedInt (fromInteger w) s
inferExprE _ (SizedFloat _ w)  = TSizedFloat (fromInteger w)
inferExprE _ (StringLit _)     = TStr
inferExprE tenv (Name n) = Map.findWithDefault TAny n tenv
-- (a builtin's call kept as a call: what the prelude declares it returns)
inferExprE _ (Builtin n) = Map.findWithDefault TAny n preludeBuiltinTypes
inferExprE tenv (BinOp op l r)
  | op `elem` ["-", "*", "/", "^", "%", "**"] =
    case (inferExprE tenv l, inferExprE tenv r) of
      (TFloat, _) -> TFloat
      (_, TFloat) -> TFloat
      _           -> TInt
  | op == "+" =
    case (inferExprE tenv l, inferExprE tenv r) of
      (TStr, _)   -> TStr
      (_, TStr)   -> TStr
      (TFloat, _) -> TFloat
      (_, TFloat) -> TFloat
      -- `+` also concatenates strings: with neither side known it could be either
      (TAny, TAny) -> TAny
      _           -> TInt
  | op `elem` ["==", "/=", "<", ">", "<=", ">="] = TInt
  | op == ":" =
    let ht = inferExprE tenv l
    in TRecord "Cons" [("head", ht), ("tail", TAny)]
  | op == ">>" =
    -- f >> g: input of f → output of g
    let lt = inferExprE tenv l
        rt = inferExprE tenv r
    in case (lt, rt) of
      (TFun a _, TFun _ d) -> TFun a d
      (TAny,     TFun _ d) -> TFun TAny d
      (TFun a _, TAny)     -> TFun a TAny
      _                    -> TAny
  | op == "<<" =
    -- f << g: input of g → output of f
    let lt = inferExprE tenv l
        rt = inferExprE tenv r
    in case (lt, rt) of
      (TFun _ b, TFun c _) -> TFun c b
      (TAny,     TFun c _) -> TFun c TAny
      (TFun _ b, TAny)     -> TFun TAny b
      _                    -> TAny
  | op == "|>" =
    -- x |> f: return type of f
    let rt = inferExprE tenv r
    in case rt of
      TFun _ ret -> ret
      _          -> TAny
  | otherwise = TAny
inferExprE tenv (App f x) =
  let fty = inferExprE tenv f
      xty = inferExprE tenv x
  in case fty of
    TFun _ ret -> ret
    TOverload alts ->
      case [(argTy, retTy) | TFun argTy retTy <- alts] of
        [] -> TAny
        pairs ->
          -- Find overloads whose argument type matches
          let matching = [ret | (argTy, ret) <- pairs, typeMatches argTy xty]
          in case matching of
               []    -> TAny              -- no overload fits: unknown
               [ret] -> ret               -- unique match
               rets  -> TOverload rets    -- multiple match: keep overloaded
    -- If f is a Name, check the type env for its return type
    _ -> case f of
      Name n -> case Map.lookup n tenv of
                  Just ty -> inferReturnType ty xty
                  _ -> TAny
      _ -> TAny
  where
    inferReturnType (TFun _ ret) _ = ret
    inferReturnType (TOverload alts) argTy =
      case [(a, r) | TFun a r <- alts] of
        [] -> TAny
        pairs ->
          let matching = [ret | (a, ret) <- pairs, typeMatches a argTy]
          in case matching of
               []    -> snd (head pairs)
               [ret] -> ret
               rets  -> TOverload rets
    inferReturnType _ _ = TAny
    -- Check if expected type is compatible with actual (simple structural match)
    typeMatches TAny _ = True
    typeMatches _ TAny = True
    -- (a value whose type is still one of several matches if any of them does)
    typeMatches e (TOverload as) = any (typeMatches e) as
    typeMatches (TOverload es) a = any (`typeMatches` a) es
    typeMatches (TVar _) _ = True
    typeMatches _ (TVar _) = True
    typeMatches TInt TInt = True
    typeMatches TFloat TFloat = True
    typeMatches TStr TStr = True
    typeMatches (TSizedInt _ _) (TSizedInt _ _) = True
    typeMatches (TSizedFloat _) (TSizedFloat _) = True
    typeMatches TInt (TSizedInt _ _) = True
    typeMatches (TSizedInt _ _) TInt = True
    typeMatches TFloat (TSizedFloat _) = True
    typeMatches (TSizedFloat _) TFloat = True
    typeMatches (TFun a1 r1) (TFun a2 r2) = typeMatches a1 a2 && typeMatches r1 r2
    typeMatches (TUnion n1 _) (TUnion n2 _) = n1 == n2
    typeMatches (TRecord t1 _) (TUnion _ tags) = t1 `elem` tags
    typeMatches (TUnion _ tags) (TRecord t2 _) = t2 `elem` tags
    typeMatches _ _ = False
inferExprE tenv (Lam p body) =
  -- Infer param type from body usage (e.g., 2*x → x :: Int)
  let inferred = inferParamFromBody tenv body p
      paramTy = if inferred /= TAny then inferred
                else TAny  -- lambda params are locally scoped, don't inherit from outer env
      tenv' = Map.insert p paramTy tenv
  in TFun paramTy (inferExprE tenv' body)
inferExprE tenv (Record tag fields) =
  TRecord tag [(bindName b, inferExprE tenv (bindBody b)) | b <- fields]
inferExprE tenv (FieldAccess e field) =
  case inferExprE tenv e of
    TRecord _ fields ->
      case lookup field fields of
        Just t  -> t
        Nothing -> TAny
    _ -> TAny
inferExprE tenv (With e bs) =
  case e of
    Name tag | not (T.null tag) && isUpper (T.head tag) ->
      TRecord tag [(bindName b, inferExprE tenv (bindBody b)) | b <- bs]
    _ -> let tenv' = foldl (\acc b -> Map.insert (bindName b) (inferExprE acc (bindBody b)) acc) tenv bs
         in inferExprE tenv' e
inferExprE tenv (ListLit es) =
  case es of
    (e:_) -> TRecord "Cons" [("head", inferExprE tenv e), ("tail", TAny)]
    []    -> TRecord "Nil" []
inferExprE tenv (Case _ alts) =
  -- Only commit to a type when every concrete branch agrees: a case whose
  -- branches build different constructors (e.g. concat's `Just v = Just v`
  -- next to list branches) has no single known type.
  -- Likewise a case that dispatches on constructors of more than one type
  -- (concat matches List's Nil and Maybe's Nothing/Just) is overloaded on
  -- its scrutinee, so the branches' types say nothing about this use.
  let altTypes = [inferExprE tenv (altBody a) | a <- alts]
      concreteTypes = filter (/= TAny) altTypes
      tags = Set.toList (Set.fromList [t | Alt (PRec t _) _ _ <- alts])
      unionsOf t = Set.fromList [n | TUnion n ts <- Map.elems tenv, t `elem` ts]
      mixedUnions = case tags of
        (_:_:_) -> Set.size (Set.unions (map unionsOf tags)) > 1
        _       -> False
      -- a branch of unknown type (Just v = v) may give anything: next to
      -- it, a constructor (Nothing) says little of the result, a number
      -- or string (default 0 ...) more
      unknownBranch = length concreteTypes < length altTypes
      structured t = case t of
        TRecord _ _ -> True
        TUnion _ _ -> True
        _ -> False
  in case concreteTypes of
       (t:rest) | not mixedUnions, all (sameShape t) rest
                , not (unknownBranch && structured t) -> t
       _ -> TAny
  where
    sameShape (TRecord t1 _) (TRecord t2 _) = t1 == t2
    sameShape (TRecord t _) (TUnion _ tags) = t `elem` tags
    sameShape (TUnion _ tags) (TRecord t _) = t `elem` tags
    sameShape (TUnion n1 _) (TUnion n2 _) = n1 == n2
    sameShape a b = a == b
inferExprE _ (Thunk e) = inferExprE Map.empty e
inferExprE _ _ = TAny

-- | Check type compatibility with type variable threading
checkCompatWith :: Map.Map Text MiType -> Maybe SrcPos -> Text -> MiType -> MiType
               -> (Map.Map Text MiType, [Warning])
checkCompatWith subst0 pos name expected actual = go subst0 expected actual
  where
    resolve subst (TVar v) =
      case Map.lookup v subst of
        Just t@(TVar v') | v' /= v -> resolve subst t
        Just t@(TVar _) -> t
        Just t           -> t
        Nothing          -> TVar v
    resolve _ t = t

    go subst TAny _ = (subst, [])
    go subst _ TAny = (subst, [])
    -- Overloaded types: succeed if ANY alternative matches
    go subst (TOverload alts) act =
      case filter (null . snd) [go subst alt act | alt <- alts] of
        ((s, _):_) -> (s, [])      -- at least one matched
        []         -> go subst (head alts) act  -- none matched; report against first
    go subst exp (TOverload alts) =
      case filter (null . snd) [go subst exp alt | alt <- alts] of
        ((s, _):_) -> (s, [])
        []         -> go subst exp (head alts)
    go subst (TVar v) act =
      let resolved = resolve subst (TVar v)
      in case resolved of
           TVar v' | v' == v ->
             if occursIn v act
             then (subst, [mkErr ("infinite type: " <> v <> " occurs in " <> prettyType act)])
             else (Map.insert v act subst, [])
           _ -> go subst resolved act
    go subst _ (TVar _) = (subst, [])
    go subst TInt TInt     = (subst, [])
    go subst TFloat TFloat = (subst, [])
    go subst TStr TStr     = (subst, [])
    go subst TInt TFloat   = (subst, [])   -- numeric compat
    go subst TFloat TInt   = (subst, [])
    -- Sized types: compatible with each other and with TInt/TFloat
    go subst (TSizedInt _ _) (TSizedInt _ _) = (subst, [])
    go subst (TSizedFloat _) (TSizedFloat _) = (subst, [])
    go subst TInt (TSizedInt _ _) = (subst, [])
    go subst (TSizedInt _ _) TInt = (subst, [])
    go subst TFloat (TSizedFloat _) = (subst, [])
    go subst (TSizedFloat _) TFloat = (subst, [])
    go subst (TSizedInt _ _) TFloat = (subst, [])
    go subst TFloat (TSizedInt _ _) = (subst, [])
    go subst (TSizedInt _ _) (TSizedFloat _) = (subst, [])
    go subst (TSizedFloat _) (TSizedInt _ _) = (subst, [])
    go subst TInt (TSizedFloat _) = (subst, [])
    go subst (TSizedFloat _) TInt = (subst, [])
    go subst (TFun ea er) (TFun aa ar) =
      let (subst', errs1) = go subst ea aa
          (subst'', errs2) = go subst' er ar
      in (subst'', errs1 ++ errs2)
    -- (True and False are 1 and 0 to == and patterns: comparisons give 1 or 0)
    go subst e a
      | isBoolT e && isIntT a || isIntT e && isBoolT a = (subst, [])
    go subst (TUnion _ tags) (TRecord atag _)
      | atag `elem` tags = (subst, [])
      | otherwise = (subst, [mkErr ("expected one of " <> T.intercalate "/" tags <> ", got " <> showTag atag)])
    go subst (TRecord etag _) (TUnion _ tags)
      | etag `elem` tags = (subst, [])  -- a Cons value is a valid List
    go subst (TUnion n1 _) (TUnion n2 _)
      | n1 == n2 = (subst, [])
    go subst (TRecord etag efields) (TRecord atag afields)
      -- two constructors of the same built-in type: a field inferred from
      -- [] (Nil) may hold [x] (Cons) elsewhere
      | etag /= atag, sameBuiltinUnion etag atag = (subst, [])
      | etag /= "" && atag /= "" && etag /= atag =
        (subst, [mkErr ("tag mismatch: expected " <> etag <> ", got " <> atag)])
      | otherwise =
        foldl (\(s, errs) (ename, etype) ->
          case lookup ename afields of
            Just atype -> let (s', e') = go s etype atype in (s', errs ++ e')
            Nothing    -> (s, errs ++ [mkErr ("missing field: " <> ename)])
          ) (subst, []) efields
    -- (a value whose type is still one of several: fine if one of them is)
    go subst e (TOverload as)
      | any (\a -> null (snd (go subst e a))) as = (subst, [])
    go subst e a =
      if e == a then (subst, [])
      else (subst, [mkErr ("expected " <> prettyType e <> ", got " <> prettyType a)])

    showTag t = if T.null t then "(untagged)" else t
    mkErr msg = TypeWarning pos name msg
    isBoolT t = case t of
      TRecord tg [] -> tg `elem` ["True", "False"]
      TUnion _ tags -> not (null tags) && all (`elem` ["True", "False"]) tags
      _ -> False
    isIntT t = case t of
      TInt -> True
      TSizedInt _ _ -> True
      _ -> False

-- | Check a binding's body against its LOCAL type annotation(s)
-- Multiple :: annotations for the same name are additive: the body
-- must satisfy at least one of them.
checkTypeBinding :: TypeEnv -> Map.Map Text [Expr] -> Binding -> [Warning]
checkTypeBinding tenv localAnnots b =
  let (annotErrs, tenv') = case Map.lookup (bindName b) localAnnots of
        Nothing -> ([], tenv)
        Just tyExprs ->
          case bindBody b of
            IntLit 0 | null (bindParams b) -> ([], tenv)
            _ -> tryAnnotations tenv tyExprs
      -- When there's no local type annotation, shadow parameter names to
      -- prevent false positives from prelude types (e.g., using `lines` as a
      -- parameter name shouldn't trigger type errors from the prelude's
      -- `lines :: Str : List` annotation).
      paramEnv = case Map.lookup (bindName b) localAnnots of
        Just _  -> tenv'  -- annotation provides proper param types via peelParams
        Nothing -> foldl (\e p -> Map.delete p e) tenv' (bindParams b)
      operandErrs = checkOperands paramEnv (bindPos b) (bindName b) (bindBody b)
  in annotErrs ++ operandErrs
  where
    -- Try each annotation; succeed if ANY matches (no errors)
    tryAnnotations tenv0 [] = ([], tenv0)
    tryAnnotations tenv0 [tyExpr] =
      let expectedType = exprToType tenv0 tyExpr
          (peeledEnv, bodyType) = peelParams tenv0 (bindParams b) expectedType
      in (checkExprAgainst peeledEnv (bindPos b) (bindName b) bodyType (bindBody b), peeledEnv)
    tryAnnotations tenv0 tyExprs =
      let results = [(checkExprAgainst peeledEnv (bindPos b) (bindName b) bodyType (bindBody b), peeledEnv)
                    | tyExpr <- tyExprs
                    , let expectedType = exprToType tenv0 tyExpr
                    , let (peeledEnv, bodyType) = peelParams tenv0 (bindParams b) expectedType]
      in case filter (null . fst) results of
           ((_, env'):_) -> ([], env')     -- at least one matched
           []            -> head results   -- none matched; report first error

-- | Peel function type layers for parameters
peelParams :: TypeEnv -> [Text] -> MiType -> (TypeEnv, MiType)
peelParams tenv [] ty = (tenv, ty)
peelParams tenv (p:ps) (TFun argTy retTy) =
  peelParams (Map.insert p argTy tenv) ps retTy
peelParams tenv (_:ps) ty = peelParams tenv ps ty

-- | Bidirectional check: push expected type into expression
checkExprAgainst :: TypeEnv -> Maybe SrcPos -> Text -> MiType -> Expr -> [Warning]
checkExprAgainst tenv pos name (TFun argTy retTy) (Lam p body) =
  let tenv' = Map.insert p argTy tenv
  in checkExprAgainst tenv' pos name retTy body
checkExprAgainst tenv pos name (TOverload alts) expr =
  -- Succeed if ANY overload matches
  let results = [checkExprAgainst tenv pos name alt expr | alt <- alts]
  in case filter null results of
       (_:_) -> []         -- at least one matched
       []    -> head results  -- none matched; report first error
checkExprAgainst tenv pos name expected expr =
  let actual = inferExprE tenv expr
  in snd (checkCompatWith Map.empty pos name expected actual)

-- | Walk an expression and report operand type mismatches
checkOperands :: TypeEnv -> Maybe SrcPos -> Text -> Expr -> [Warning]
checkOperands tenv0 pos0 name expr0 = snd (go pos0 tenv0 0 expr0)
  where
    -- `pos` is the innermost enclosing binding with a source position, so an
    -- error inside a block statement points at that statement's line.
    bpos pos b = maybe pos Just (bindPos b)
    go pos tenv c (BinOp op l r) =
      let lt = inferExprE tenv l
          rt = inferExprE tenv r
          (opErrs, c1) = case Map.lookup op tenv of
            Just opTy ->
              let (freshTy, c') = freshenType c opTy
              in case freshTy of
                TFun argL (TFun argR _) ->
                  let (subst1, errs1) = checkCompatWith Map.empty pos name argL lt
                      (_,      errs2) = checkCompatWith subst1    pos name argR rt
                  in (errs1 ++ errs2, c')
                _ -> ([], c')
            _ -> ([], c)
          (c2, errs1) = go pos tenv c1 l
          (c3, errs2) = go pos tenv c2 r
      in (c3, opErrs ++ errs1 ++ errs2)
    go pos tenv c (App f x) =
      let fty0 = inferExprE tenv f
          xty = inferExprE tenv x
          (fty, c1) = freshenType c fty0
          argErrs = case fty of
            TFun argTy _ -> snd (checkCompatWith Map.empty pos name argTy xty)
            TOverload alts ->
              -- Try each overload; succeed if any function alternative accepts the arg
              let results = [checkCompatWith Map.empty pos name argTy xty
                            | TFun argTy _ <- alts]
              in if null results || any (null . snd) results then [] else snd (head results)
            _ -> []
          -- if-branch consistency: if cond thenBranch elseBranch
          -- Pattern: App (App (App (Name "if") _cond) thenBr) elseBr
          ifErrs = case f of
            App (App (Name "if") _) thenBr ->
              let thenTy = inferExprE tenv thenBr
                  elseTy = xty
                  -- if picks one of two values: records of different
                  -- shapes are fine (the caller sees whichever it gets)
                  records = case (thenTy, elseTy) of
                    (TRecord _ _, TRecord _ _) -> True
                    _ -> False
              in if thenTy /= TAny && elseTy /= TAny && not records && not (differentCtors thenTy elseTy)
                 then snd (checkCompatWith Map.empty pos name thenTy elseTy)
                 else []
            _ -> []
          (c2, errs1) = go pos tenv c1 f
          (c3, errs2) = go pos tenv c2 x
      in (c3, argErrs ++ ifErrs ++ errs1 ++ errs2)
    go pos tenv c (Lam p body) = go pos (Map.delete p tenv) c body
    -- names bound locally (block bindings, pattern variables) are not the
    -- outer definitions of the same name: their types are unknown here
    go pos tenv0 c (With body bs)  =
      let tenv = foldr Map.delete tenv0 [bindName b | b <- bs, bindDomain b `elem` [Value, Lazy]]
          (c1, e1) = go pos tenv c body
          (c2, e2) = foldl (\(ci, ei) b -> let (ci', ei') = go (bpos pos b) tenv ci (bindBody b) in (ci', ei ++ ei')) (c1, []) bs
      in (c2, e1 ++ e2)
    go pos tenv c (Case scrut alts) =
      let (c1, bodyErrs) = foldl (\(ci, ei) (Alt pat _ body) -> let (ci', ei') = go pos (Set.foldr Map.delete tenv (patVars pat)) ci body in (ci', ei ++ ei')) (c, []) alts
          exhaustErrs = checkExhaustiveness tenv pos name scrut alts
      in (c1, bodyErrs ++ exhaustErrs)
    go pos tenv c (Record _ bs) =
      foldl (\(ci, ei) b -> let (ci', ei') = go (bpos pos b) tenv ci (bindBody b) in (ci', ei ++ ei')) (c, []) bs
    go pos tenv c (ListLit es) =
      let (c1, elemErrs) = foldl (\(ci, ei) e -> let (ci', ei') = go pos tenv ci e in (ci', ei ++ ei')) (c, []) es
          -- Check list element type consistency: all elements should match first
          consistencyErrs = case es of
            (e0:rest) ->
              let t0 = inferExprE tenv e0
              in if t0 == TAny then []
                 else concatMap (\e ->
                   let ti = inferExprE tenv e
                   in if ti == TAny || differentCtors t0 ti then []
                      else snd (checkCompatWith Map.empty pos name t0 ti)) rest
            _ -> []
      in (c1, elemErrs ++ consistencyErrs)
    go pos tenv c (FieldAccess e _) = go pos tenv c e
    go pos tenv c (Thunk e)       = go pos tenv c e
    go _ _ c _             = (c, [])

-- | Constructors of the same built-in union (List, Maybe, Bool)
sameBuiltinUnion :: Text -> Text -> Bool
sameBuiltinUnion a b = any (\u -> a `elem` u && b `elem` u)
  [["Nil", "Cons"], ["Nothing", "Just"], ["True", "False"]]

-- | Two values built with different constructors (`Nothing` / `Just x`)
-- are alternatives of a sum type, so branches or list elements may differ
-- this way without being a type error.
differentCtors :: MiType -> MiType -> Bool
differentCtors (TRecord a _) (TRecord b _) = a /= b
differentCtors _ _ = False

-- | Freshen type variables with a counter to give each call site unique type vars
freshenType :: Int -> MiType -> (MiType, Int)
freshenType c ty =
  let tvars = collectTVars ty
  in if Set.null tvars then (ty, c)
     else let pairs = zip (Set.toList tvars) [c..]
              subst = Map.fromList [(v, TVar (v <> "$" <> T.pack (show i))) | (v, i) <- pairs]
              c' = c + length pairs
          in (applySubst subst ty, c')

collectTVars :: MiType -> Set.Set Text
collectTVars (TVar v)       = Set.singleton v
collectTVars (TFun a b)     = Set.union (collectTVars a) (collectTVars b)
collectTVars (TRecord _ fs) = Set.unions [collectTVars t | (_, t) <- fs]
collectTVars (TOverload ts) = Set.unions (map collectTVars ts)
collectTVars _              = Set.empty

applySubst :: Map.Map Text MiType -> MiType -> MiType
applySubst s (TVar v)       = Map.findWithDefault (TVar v) v s
applySubst s (TFun a b)     = TFun (applySubst s a) (applySubst s b)
applySubst s (TRecord t fs) = TRecord t [(n, applySubst s ty) | (n, ty) <- fs]
applySubst s (TOverload ts) = TOverload (map (applySubst s) ts)
applySubst _ t              = t

-- | Check pattern exhaustiveness for case expressions over known union types
checkExhaustiveness :: TypeEnv -> Maybe SrcPos -> Text -> Expr -> [Alt] -> [Warning]
checkExhaustiveness tenv pos name scrut alts =
  -- If any alt has a wildcard/variable pattern, it's exhaustive
  if any isWildcardAlt alts then []
  else case inferExprE tenv scrut of
    TUnion uname tags ->
      let coveredTags = Set.fromList (concatMap altTags alts)
          missingTags = filter (`Set.notMember` coveredTags) tags
      in if null missingTags then []
         else [GeneralWarning pos (name <> ": non-exhaustive pattern match on " <> uname
               <> ", missing: " <> T.intercalate ", " missingTags)]
    _ -> []
  where
    isWildcardAlt (Alt PWild _ _) = True
    isWildcardAlt (Alt (PVar _) _ _) = True
    isWildcardAlt _ = False
    altTags (Alt (PRec tag _) _ _) = [tag]
    altTags (Alt (PLit (StringLit tag)) _ _) = [tag]
    altTags _ = []

-- | Run type checking on all value bindings.
-- Called at the end of evalBindings to integrate type checking into the unified reducer.
typeCheckBindings :: Env -> [Binding] -> [Warning]
typeCheckBindings env bindings =
  let -- Local type annotations: only from user code, not prelude
      localAnnots = Map.fromListWith (++) [(bindName b, [bindBody b])
                                          | b <- bindings, bindDomain b == Type
                                          , not (isPreludePos (bindPos b))]
      tenv = collectTypeEnv env bindings
      -- Only check value/lazy bindings, not annotation bindings
      valueBinds = filter (\b -> bindDomain b == Value || bindDomain b == Lazy) bindings
      reduced = Set.fromList [ bindName b | b <- bindings, isReducedMarker' b ]
      origWarns = concatMap (checkTypeBinding tenv localAnnots . dropCompilesBranches) valueBinds
                  -- (not a body the compiler already reduced, a module's
                  -- function hoisted out of it: a value made by r <- (f = v)
                  -- reads there as a literal, which it was not written as)
                  ++ concatMap (ctorLiteralWarns env) [ b | b <- valueBinds, not (bindName b `Set.member` reduced) ]
      -- Also check reduced bodies for operand errors: after inlining,
      -- composition type mismatches (e.g. 2 * toString(...)) become visible.
      reducedWarns = concatMap (\b ->
        case envLookup (bindName b) env of
          Just val | not (isPreludePos (bindPos b)), isConcrete val ->
            checkOperands tenv (bindPos b) (bindName b) val
          _ -> []) valueBinds
  in origWarns ++ reducedWarns

-- | A binding as its source is checked: without the code an
-- `if (compiles #(...))` keeps for when that code compiles (it is the code
-- compiles checked, and what is left of it is checked where it is used,
-- in the reduced body); the other branch stands for the whole `if`.
dropCompilesBranches :: Binding -> Binding
dropCompilesBranches b = b { bindBody = go (bindBody b) }
  where
    go e = case e of
      App (App (App i c) _) other | isNamed "if" i, isCompilesCall c -> go other
      _ -> mapChildren go e
    isCompilesCall c = case c of
      App g (Quote _) -> isNamed "compiles" g
      _ -> False
    isNamed n g = case g of
      Name m -> stripShadowPrefix m == n
      Builtin m -> m == n
      _ -> False

-- | `Tag (fields)` for a declared constructor names exactly its fields:
-- Rect (width = 3; height = 4) is Rect 3 4; a missing or unknown field is
-- an error. (A tag that was never declared takes any fields.)
ctorLiteralWarns :: Env -> Binding -> [Warning]
ctorLiteralWarns env b =
  [ TypeWarning (bindPos b) (bindName b) msg
  | (Record tag bs, local) <- universe Map.empty (bindBody b), not (T.null tag), not (null bs)
  , Just declared <- [maybe (ctorFields env tag) id (Map.lookup tag local)]
  , let given = map bindName bs
        missing = filter (`notElem` given) declared
        unknown = filter (`notElem` declared) given
  , msg <- [ tag <> ": missing field " <> T.intercalate ", " missing | not (null missing) ]
        ++ [ tag <> ": no field " <> T.intercalate ", " unknown
             <> (if null declared then " (it has no fields)" else " (its fields are " <> T.intercalate ", " declared <> ")")
             <> wrapHint tag declared
           | not (null unknown) ] ]
  where
    -- Tag (a = 1) names Tag's fields; to put a record in one, say so
    wrapHint tag [f] = "; to wrap a record, write " <> tag <> " (" <> f <> " = (...))"
    wrapHint _ _ = ""
    -- each expression with the constructors declared by enclosing blocks
    -- (Nothing: a local binding of that name that is not a constructor)
    universe local e =
      let local' = case e of
            With _ bs -> declares local bs
            Namespace bs -> declares local bs
            _ -> local
      in (e, local') : case e of
           Quote _ -> []
           _ -> concatMap (universe local') (exprChildren e)
    declares local bs = foldl (\m d -> Map.insert (bindName d) (ctorOf d) m) local
      [ d | d <- bs, Just (c, _) <- [T.uncons (bindName d)], isUpper c, bindDomain d == Value ]
    ctorOf d = case collectLams (bindBody d) of
      (_, Record t fs) | t == bindName d -> Just (map bindName fs)
      _ -> Nothing

isPreludePos :: Maybe SrcPos -> Bool
isPreludePos (Just pos) = "<prelude>" `isPrefixOf` srcFile pos
isPreludePos Nothing    = False

-- ══════════════════════════════════════════════════════════════════
-- ── Trait domain: checking :~ annotations within the unified reducer
-- ══════════════════════════════════════════════════════════════════

type Effects = Set.Set Text
type TraitEnv = Map.Map Text Effects

-- | World capability map (leaf effects)
worldCapabilities :: [([Text], Effects)]
worldCapabilities =
  [ (["io", "println"],         Set.singleton "console")
  , (["io", "print"],           Set.singleton "console")
  , (["io", "readLine"],        Set.singleton "console")
  , (["io", "eprintln"],        Set.singleton "console")
  , (["io", "eprint"],          Set.singleton "console")
  , (["fs", "read", "file"],    Set.singleton "fs.read")
  , (["fs", "read", "exists"],  Set.singleton "fs.read")
  , (["fs", "write", "file"],   Set.singleton "fs.write")
  , (["fs", "write", "append"], Set.singleton "fs.write")
  , (["fs", "write", "remove"], Set.singleton "fs.write")
  , (["fs", "write", "mkdir"],  Set.singleton "fs.write")
  , (["fs", "read", "list"],    Set.singleton "fs.read")
  , (["fs", "read", "stat"],    Set.singleton "fs.read")
  , (["fs", "read", "lstat"],   Set.singleton "fs.read")
  , (["fs", "read", "link"],    Set.singleton "fs.read")
  , (["io", "readAll"],         Set.singleton "console")
  , (["time", "now"],           Set.singleton "time")
  , (["time", "monotonic"],     Set.singleton "time")
  , (["time", "sleep"],         Set.singleton "time")
  , (["random", "bytes"],       Set.singleton "random")
  , (["random", "seed"],        Set.singleton "random")
  , (["process", "exec"],       Set.singleton "process")
  , (["process", "run"],        Set.singleton "process")
  , (["process", "exit"],       Set.singleton "process")
  , (["process", "spawn"],         Set.singleton "process")
  , (["process", "write"],         Set.singleton "process")
  , (["process", "readLine"],      Set.singleton "process")
  , (["process", "read"],          Set.singleton "process")
  , (["process", "closeInput"],    Set.singleton "process")
  , (["process", "put"],           Set.singleton "process")
  , (["process", "get"],           Set.singleton "process")
  , (["process", "wait"],          Set.singleton "process")
  , (["process", "kill"],          Set.singleton "process")
  , (["task", "spawn"],         Set.singleton "task")
  , (["task", "await"],         Set.singleton "task")
  , (["task", "try"],           Set.singleton "task")
  , (["task", "channel"],       Set.singleton "task")
  , (["task", "send"],          Set.singleton "task")
  , (["task", "recv"],          Set.singleton "task")
  , (["task", "recv'"],         Set.singleton "task")
  , (["task", "cancel"],        Set.singleton "task")
  , (["task", "close"],         Set.singleton "task")
  , (["getEnv"],                Set.singleton "env")
  , (["argv"],                  Set.empty)
  -- (the web's: see targetWorld)
  , (["fetch"],                 Set.singleton "net")
  , (["page", "set"],           Set.singleton "page")
  , (["page", "send"],          Set.singleton "page")
  , (["page", "recv"],          Set.singleton "page")
  , (["page", "serve"],         Set.singleton "page")
  ]

-- | What a program is compiled for: a native program (C), or one for the
-- web (C to WebAssembly, run in a browser or node), its tasks on threads
-- of their own (Web Workers), taking turns (async), or neither
data Target = Native | Web Threads deriving (Eq, Show)
data Threads = ThreadsNone | ThreadsWorkers | ThreadsAsync deriving (Eq, Show)

-- | The world's capabilities on a target. The web has no files, other
-- programs, standard input or environment: of world.process, only exit.
-- It has the page, and fetch where something can wait for the answer.
targetWorld :: Target -> [([Text], Effects)]
targetWorld Native = filter (not . webOnly . fst) worldCapabilities
  where webOnly p = p == ["fetch"] || take 1 p == ["page"]
targetWorld (Web th) = filter (onWeb . fst) worldCapabilities
  where
    onWeb p = case p of
      ["fetch"] -> th /= ThreadsNone
      ["page", "recv"] -> th /= ThreadsNone
      ("fs" : _) -> False
      ("process" : rest) -> rest == ["exit"]
      ["io", "readLine"] -> False
      ["io", "readAll"] -> False
      ["getEnv"] -> False
      _ -> True

-- | Derived alias map: prefix → union of matching effects
worldAliases :: Map.Map Text Effects
worldAliases =
  Map.fromListWith Set.union
    [ (T.intercalate "." prefix, effs)
    | (path, effs) <- worldCapabilities
    , prefix <- tail (inits path)
    ]
  where
    inits :: [a] -> [[a]]
    inits []     = [[]]
    inits (x:xs) = [] : map (x:) (inits xs)

-- | Collect trait declarations into effect sets
collectTraitEnv :: Env -> [Binding] -> TraitEnv
collectTraitEnv env bindings =
  let raw = [(bindName b, ty) | b <- bindings, Just ty <- [Map.lookup (bindName b) (envTraits env)]]
  in foldl (\tenv (name, expr) -> Map.insert name (resolveEffects tenv expr) tenv) Map.empty raw

-- | Resolve a trait expression to a set of effect names
resolveEffects :: TraitEnv -> Expr -> Effects
resolveEffects tenv (ListLit es)     = Set.unions (map (resolveEffects tenv) es)
resolveEffects tenv (Record "Nil" _) = Set.empty
resolveEffects tenv (Record "Cons" bs) =
  let hd = case [bindBody b | b <- bs, bindName b == "head"] of
              [e] -> resolveEffects tenv e
              _   -> Set.empty
      tl = case [bindBody b | b <- bs, bindName b == "tail"] of
              [e] -> resolveEffects tenv e
              _   -> Set.empty
  in Set.union hd tl
resolveEffects tenv (Name n) = resolveEffectName tenv n
resolveEffects tenv (FieldAccess e f) = resolveEffectName tenv (dotName e f)
resolveEffects _ _ = Set.empty

resolveEffectName :: TraitEnv -> Text -> Effects
resolveEffectName tenv n =
  case Map.lookup n tenv of
    Just effects -> effects
    Nothing -> case Map.lookup n worldAliases of
      Just effects -> effects
      Nothing      -> Set.singleton n

dotName :: Expr -> Text -> Text
dotName (Name n) f        = n <> "." <> f
dotName (FieldAccess e f1) f2 = dotName e f1 <> "." <> f2
dotName _ f               = f

-- | A lambda applied to its argument, given the argument reduced (ar0: the
-- caller's, when it has reduced it already; lazy, reduced only if a rule
-- needs it): reduced once, whichever rules look at it. (done: the caller
-- has reduced it, and it has no effect: then it is what the parameter
-- stands for, reduced, wherever it is used, not reduced there again.)
isLamExpr :: Expr -> Bool
isLamExpr e = case e of
  Lam _ _ -> True
  _ -> False

reduceLamArg :: Int -> Env -> Text -> Expr -> Expr -> Expr -> Bool -> Expr
reduceLamArg d env p body arg ar0 _
  | usedTwice p body
  , ar <- ar0
  , isSharedComputation ar =
    let used = Set.unions [ exprFreeVars ar, exprAllVars body, Map.keysSet (envMap env)
                          , envFVCache env ]
        fresh = freshName p used
        body' = substExpr p (Name fresh) body
        env' = (envInsert fresh (Name fresh) env)
                 { envLetBound = Set.insert fresh (envLetBound env) }
        result = reduceD (d - 1) env' body'
        binding = Binding { bindName = fresh, bindParams = [], bindBody = ar
                          , bindDomain = Value, bindPos = Nothing }
    in if fresh `Set.member` exprFreeVars result
         then With result [binding]
         else result
  where
    usedTwice v e = length (take 2 (occ v e)) >= 2
    occ v (Name n) | n == v = [()]
    -- (a use in a function made in the body counts as many: the function
    -- may be called any number of times, as fold's is, each call redoing
    -- the computation substituted into it)
    occ v (Lam q b) | lamParamName q /= v = if null (occ v b) then [] else [(), ()]
                    | otherwise = []
    occ v e = concatMap (occ v) (exprChildren e)
    isSharedComputation e = case e of
      -- (a C call too: one marked pure is substituted otherwise)
      App _ _       -> True
      BinOp _ _ _   -> True
      Case _ _      -> True
      -- (a module's function read from outside: a function, as a lambda
      -- is, with nothing to compute once)
      With _ _      -> not (withFn e)
      -- (a field of one: (f x).a computes f x as much as f x does)
      FieldAccess i _ -> isSharedComputation i
      _             -> False
-- A parameter used more than once given a record whose fields are
-- computations (what an inlined function made: qmul's product): each such
-- field bound once, the parameter the record of their names. Its fields'
-- reads fold to the names, its tag stays known; substituted, the record
-- would copy a field's whole expression into each read (rotate q v =
-- xyz (qmul (qmul q v) (conj q)), each of the outer product's 16 reads of
-- the inner one's fields a copy of a field).
reduceLamArg d env p body arg ar0 _
  | sharesFields arg
  , length (take 2 (occurrences p body)) >= 2
  -- (an effect in a field is still made once, as the call made it: no
  -- copy of it is made, as substituting would)
  , Just (rec, outer) <- recordOf ar0
  , (shared, bs) <- shareFields (readsOf p body) used0 p rec
  , not (null bs && null outer) =
    let env' = foldl (\e b -> (envInsert (bindName b) (Name (bindName b)) e)
                                 { envLetBound = Set.insert (bindName b) (envLetBound e) }) env (outer ++ bs)
        result = reduceAppLam d env' p body shared
        -- (those the result uses, and those they use in turn)
        need = closureNsDeps (outer ++ bs) (exprFreeVars result) (Set.fromList (map bindName (outer ++ bs)))
        wrap bs' r = case [ b | b <- bs', bindName b `Set.member` need ] of
          [] -> r
          kept -> With r kept
    in wrap outer (wrap bs result)
  where
    -- (a record, or one an inlined function made with bindings of its
    -- own around it: those bound outside the call, when their names are
    -- not the body's)
    recordOf e = case e of
      Record _ _ -> Just (e, [])
      With b wbs
        | all (\x -> bindDomain x == Value && null (bindParams x)) wbs
        , not (any ((`Set.member` bodyNames) . bindName) wbs)
        , Just (r, o) <- recordOf b -> Just (r, wbs ++ o)
      _ -> Nothing
    bodyNames = Set.unions [ exprAllVars body, Map.keysSet (envMap env), envFVCache env ]
    sharesFields e = case e of
      App _ _ -> not (isCFunctionCall e)
      FieldAccess _ _ -> True
      _ -> False
    occurrences v (Name n) | n == v = [()]
    occurrences v e = concatMap (occurrences v) (exprChildren e)
    used0 = Set.unions [ exprAllVars body, exprAllVars arg, Map.keysSet (envMap env), envFVCache env ]
-- A parameter used more than once whose argument is not shared above (a
-- constructor application, a record, ...): reduce the argument once rather
-- than once per use. Nested calls such as  f (g (f x))  with f using its
-- parameter several times would otherwise redo the inner work at every use,
-- at every level: exponential time for a small result.
reduceLamArg d env p body arg ar0 _
  | needsReduction arg
  , length (take 2 (occurrences p body)) >= 2
  , ar <- ar0
  , ar /= arg
  , not (isWorldTainted env ar) =
    reduceAppLam d env p body ar
  where
    needsReduction e = case e of
      App _ _ -> not (isCFunctionCall e)
      Record _ _ -> True
      FieldAccess _ _ -> True
      _ -> False
    occurrences v (Name n) | n == v = [()]
    occurrences v e = concatMap (occurrences v) (exprChildren e)
-- A parameter the body never uses: the argument is still evaluated (calls
-- are strict) when it has an effect, before the body.
reduceLamArg d env p body arg ar0 _
  | not (lamParamName p `Set.member` exprFreeVars body)
  , hasEffect env arg            -- checked before reducing: arguments left
  , ar <- ar0                    -- unreduced must stay so (call-by-name)
  , hasEffect env ar =
    let used = Set.unions [ exprFreeVars ar, exprAllVars body, Map.keysSet (envMap env), envFVCache env ]
        fresh = freshName "_arg" used
    in With (reduceD (d - 1) env body)
            [Binding { bindName = fresh, bindParams = [], bindBody = ar, bindDomain = Value, bindPos = Nothing }]
reduceLamArg d env p body arg ar0 done
  | done, ar0 /= arg, not (isWorldTainted env ar0) = reduceAppLam d env p body ar0
reduceLamArg d env p body arg _ _ = reduceAppLam d env p body arg

-- | How a parameter is used in a body: each use's path of fields read
-- (p.a.b: [a, b]; p itself, given on whole: [])
readsOf :: Text -> Expr -> [[Text]]
readsOf p = go
  where
    go e = case e of
      FieldAccess _ _ | Just path <- pathOf e -> [path]
      Name n | n == p -> [[]]
      Lam q _ | lamParamName q == p -> []
      Quote _ -> []
      _ -> concatMap go (exprChildren e)
    pathOf e = case e of
      Name n | n == p -> Just []
      FieldAccess x f -> (++ [f]) <$> pathOf x
      _ -> Nothing

-- | A record argument with each field that is a computation worth sharing
-- bound to a fresh name (named for the parameter and field: q_x), a
-- record's field that is itself a record in turn: the record of the names,
-- and the bindings (none: nothing to share). Worth sharing: read more than
-- once (or the record given on whole, its reads not known), and more than
-- a few nodes: a small one copied costs less than a binding.
shareFields :: [[Text]] -> Set.Set Text -> Text -> Expr -> (Expr, [Binding])
shareFields reads used0 p e0 = let (e, (_, bs)) = go [] p e0 (used0, []) in (e, reverse bs)
  where
    -- (the reads of the field at path: one reading it or within it, or
    -- many, when a use takes a record it is in whole)
    readsAt path
      | any (\r -> length r < length path && r `isPrefixOf` path) reads = 2 :: Int
      | otherwise = length (filter (path `isPrefixOf`) reads)
    go path pre e st = case e of
      Record t fbs ->
        let step (acc, st') fb =
              let (v, st'') = go (path ++ [bindName fb]) (pre <> "_" <> bindName fb) (bindBody fb) st'
              in (fb { bindBody = v } : acc, st'')
            (fbs', st1) = foldl step ([], st) fbs
        in (Record t (reverse fbs'), st1)
      _ | trivial e || readsAt path < 2 || exprSize e <= minShared -> (e, st)
        | otherwise ->
            let (used, bs) = st
                n = freshName pre (Set.union used (exprAllVars e))
                b = Binding { bindName = n, bindParams = [], bindBody = e
                            , bindDomain = Value, bindPos = Nothing }
            in (Name n, (Set.insert n used, b : bs))
    minShared = 6
    -- (nothing to share: a name, a literal, a function, a field of a name)
    trivial e = case e of
      Name _ -> True
      FieldAccess (Name _) _ -> True
      Lam _ _ -> True
      Builtin _ -> True
      _ -> isConcrete e

-- | Apply a lambda by binding its parameter to the argument (the general
-- case of reduceApp).
reduceAppLam :: Int -> Env -> Text -> Expr -> Expr -> Expr
reduceAppLam d env0 p body arg =
  let env = env0 { envInlined = True }
      d' = d - 1
      argFVs = exprFreeVars arg
      -- When the arg is a CFunction call, bind it via With so the Name handler's
      -- isCFunctionCall guard doesn't produce a dangling Name reference.
      needsLetBind = isCFunctionCall arg && not (isPureTrait p env)
      -- Check if p appears free in any env value.  Adding p to the env
      -- would silently re-bind those occurrences (dynamic scope leak).
      -- Example: env has  a_0 → Name "a"  from an earlier alpha-rename.
      -- If we now insert  a → acc  without renaming, lookups of a_0 chain
      -- through Name "a" and land on acc instead of the outer free variable.
      envValsCaptureP = p `Set.member` envFVCache env
      -- (this also covers the values of the body's free names: envFVCache
      -- includes the free variables of every value in env)
      needsRename = envValsCaptureP || p `Set.member` argFVs
  in if needsRename
     -- Param name collides — alpha-rename to avoid capture
     then let allNames = Set.unions [argFVs, exprAllVars body, Map.keysSet (envMap env)]
              fresh = freshName p allNames
              body' = substExpr p (Name fresh) body
          in if needsLetBind
             then let env' = (envInsert fresh (Name fresh) env) { envLetBound = Set.insert fresh (envLetBound env) }
                      result = reduceD d' env' body'
                      binding = Binding { bindName = fresh, bindParams = []
                                        , bindBody = arg, bindDomain = Value, bindPos = Nothing }
                  in if fresh `Set.member` exprFreeVars result
                     then With result [binding]
                     else result
             else let env' = (envInsert fresh arg env) { envLetBound = Set.delete fresh (envLetBound env) }
                  in reduceD d' env' body'
     else if needsLetBind
          then let env' = (envInsert p (Name p) env) { envLetBound = Set.insert p (envLetBound env) }
                   result = reduceD d' env' body
                   binding = Binding { bindName = p, bindParams = []
                                     , bindBody = arg, bindDomain = Value, bindPos = Nothing }
               in if p `Set.member` exprFreeVars result
                  then With result [binding]
                  else result
          else let -- Clear p from envLetBound: lambda params shadow let bindings
                   env' = (envInsert p arg env) { envLetBound = Set.delete p (envLetBound env) }
               in reduceD d' env' body

-- | Reduce a function argument. A recursive function passed as a value
-- (map f xs, where f calls itself) stays a name: its lambda would be applied
-- by plain beta reduction wherever it lands, which bypasses the recursion
-- unroll limit and expands without bound. Calls (f x) go through the
-- recursive-call path in reduceD App instead.
reduceArg :: Int -> Env -> Expr -> Expr
reduceArg _ env (Name n0)
  | n <- resolveAlias env n0
  , envIsRec n env
  , Just v <- envLookup n env
  , isFunction v = Name n
  where isFunction (Lam _ _) = True
        isFunction (With (Lam _ _) _) = True
        isFunction _ = False
reduceArg d env e = pruneDeadWith (reduceD d env e)

-- | Drop With bindings the body does not use, when every binding is a
-- function or a constant (no effects to keep). A module function's value
-- carries its helpers this way; once applied to known arguments the result
-- may no longer need them, and the wrapper would hide that it is a known
-- value.
pruneDeadWith :: Expr -> Expr
pruneDeadWith w@(With body bs)
  | all (inert . bindBody) bs
  , not (mentionsCode body)
  , Set.null (Set.intersection (exprFreeVars body) (Set.fromList (map bindName bs)))
  = pruneDeadWith body
  | otherwise = w
  where -- quoted code names variables inside data (Var records), where
        -- exprFreeVars does not see them
        mentionsCode e = case e of
          Quote _ -> True
          Splice _ -> True
          Record "Var" _ -> True
          _ -> any mentionsCode (exprChildren e)
        inert (Lam _ _) = True
        inert (With (Lam _ _) _) = True
        inert x = isConcrete x
pruneDeadWith e = e

-- | Follow a chain of name aliases (a parameter bound to another name).
resolveAlias :: Env -> Text -> Text
resolveAlias env = go (16 :: Int)
  where
    go 0 n = n
    go k n = case envLookup n env of
      Just (Name m) | m /= n -> go (k - 1) m
      _ -> n

-- | Whether exprSize e > n, without walking more of e than needed.

sizeExceeds :: Int -> Expr -> Bool
sizeExceeds n e = go [e] 0
  where
    go [] k = k > n
    go (x:xs) k
      | k > n = True
      | otherwise = go (exprChildren x ++ xs) (k + 1)

-- | A function head that can stay in residual code as written: a let- or
-- module-bound name (not a parameter, which is substituted away), or a
-- module member (m.parse).
isNamedFn :: Env -> Expr -> Bool
isNamedFn env (Name n) = n `Set.member` envLetBound env
-- (a module's function: not a field of a parameter bound to a value here,
-- whose name would be left in the call with nothing binding it)
isNamedFn env (FieldAccess (Name m) _) =
  m `Set.member` envLetBound env || not (Map.member m (envMap env))
isNamedFn _ _ = False

-- ── Compile-time evaluation with the interpreter ──────────────────

-- | A call whose arguments are all known, evaluated by the interpreter
-- (Core.Eval) instead of by symbolic unrolling, which is far slower for
-- loops over constant data (parsing a constant string, building a table).
-- The call is closed over the definitions it uses from env; anything that
-- depends on the world, C functions or unknown values is left to the
-- reducer. The result is used only when it is plain data (numbers,
-- strings, records, lists) of reasonable size.
evalConstCall :: Int -> Env -> Expr -> Maybe Expr
evalConstCall d env call = evalConstCallAs True key (exprSize call) d env call
  where key = case collectApp call of
          (Name n, _) -> n
          _ -> ""

-- | The function a call's head names, if known: by its name in scope, or
-- as a module's member; and the name (for evalTooBig)
calledFn :: Int -> Env -> Expr -> Maybe (Text, Expr)
calledFn d env hd = case hd of
  Name n0 | n <- resolveAlias env n0, not (envIsRec n env), Just v <- envLookup n env -> Just (n, v)
  FieldAccess (Name m) f | Map.member m (envMap env) -> Just (m <> "." <> f, reduceD d env hd)
  _ -> Nothing

-- | What an argument is, for inlining: a function, a value known at
-- compile time (a number, a record or constructor: what a case or a field
-- access can fold on), or not known
data ArgKind = ArgFn | ArgKnown | ArgUnknown
  deriving (Eq, Show)

-- | An argument's kind as written (not reduced: reducing it could reduce
-- what the call never uses, an if's branches)
argKindOf :: Env -> Expr -> ArgKind
argKindOf env x = case x of
  Lam _ _ -> ArgFn
  IntLit _ -> ArgKnown
  FloatLit _ -> ArgKnown
  StringLit _ -> ArgKnown
  SizedInt {} -> ArgKnown
  SizedFloat {} -> ArgKnown
  Record _ _ -> ArgKnown
  ListLit _ -> ArgKnown
  BinOp _ l r | argKindOf env l == ArgKnown, argKindOf env r == ArgKnown -> ArgKnown
  Name n -> case envLookup n env of
    Just v | isLamValue v -> ArgFn
           | isConcrete v || recordLike v -> ArgKnown
    _ -> ArgUnknown
  -- (an expression of known values and functions: secs - floor secs,
  -- secs known)
  _ | fvs <- Set.toList (exprFreeVars x), not (null fvs)
    , all (\n -> maybe False (\v -> isConcrete v || recordLike v || isLamValue v) (envLookup n env)) fvs
    , any (\n -> maybe False (\v -> isConcrete v || recordLike v) (envLookup n env)) fvs -> ArgKnown
    | otherwise -> ArgUnknown

-- | A reduced argument's kind
reducedArgKind :: Expr -> ArgKind
reducedArgKind x
  | isLamValue x = ArgFn
  | isConcrete x || recordLike x = ArgKnown
  | otherwise = ArgUnknown

-- | The tags of quoted code's records (see quoteExpr)
quotedTags :: Set.Set Text
quotedTags = Set.fromList
  [ "Int", "Float", "SizedInt", "SizedFloat", "String", "Var", "Op", "App", "Lam", "Rec"
  , "Case", "List", "Thunk", "Access", "With", "Let", "Quote", "Splice", "Builtin" ]

-- | Whether a function quotes any of its parameters (#then)
quotesParams :: Expr -> Bool
quotesParams e = case e of
  Lam p b -> isQuotedParam p || quotesParams b
  _ -> False

-- | Whether reflectWith keeps calls of the helper n as calls
keptHelper :: Env -> Text -> Bool
keptHelper env n = case envKeep env of
  KeepNone -> False
  KeepAll -> not (envIsRec n env)
  KeepOnly ns -> n `Set.member` ns

-- | Whether a call of a helper reflectWith keeps, given arguments of these
-- kinds (the call's own, then those after it), stays a call: given all
-- its arguments, not a function among them (specialised on, inlined),
-- nor all of them known (folded)
reflectKeepsCall :: Expr -> [ArgKind] -> Bool
reflectKeepsCall fn kinds =
  let ks = take (fnArity fn) kinds
  in length ks == fnArity fn && ArgFn `notElem` ks && any (== ArgUnknown) ks

-- | Whether a call of a large named function fn, given arguments of these
-- kinds (the first the call's own, then those after it), stays a call
-- rather than having fn inlined. Inlined when an argument known at the
-- call is one fn's body folds on, by how much it would: its size less a
-- discount for each such argument is at most maxInlineSize (the measure
-- GHC's simplifier makes). A function given one it calls, or reflects,
-- is always inlined: specialising on it pays (and reflect needs it).
keepCall :: Env -> Expr -> [ArgKind] -> Bool
keepCall env fn kinds
  | any (\(k, u) -> k == ArgFn && useSeen u) (zip kinds uses) = False
  | ArgFn `elem` kinds && reflectsIn env fn = False
  -- (all its arguments known, or all it is given, as d.daysInMonth 2024
  -- given to map: the call is likely to fold away)
  | all (/= ArgUnknown) (take (fnArity fn) kinds) = False
  | otherwise = sizeExceeds (maxInlineSize + discount) fn
  where
    uses = paramUses fn
    discount = sum [ useDiscount u | (ArgKnown, u) <- zip kinds uses ]

-- | How a function's body uses one parameter
data ParamUse = ParamUse
  { useApplied :: !Bool  -- called
  , useCases :: !Int     -- the code a case on it drops when it is known
  , useFields :: !Int    -- fields read of it
  , useOps :: !Int       -- operands of operators
  , useSeen :: !Bool     -- used at all (passed on, too)
  }

-- | What knowing a parameter folds, in nodes
useDiscount :: ParamUse -> Int
useDiscount u = (if useApplied u then 20 else 0) + useCases u + 10 * useFields u + 2 * useOps u

-- | How fn's body uses each of its parameters, in order. Remembered per
-- function value: asked at each call of it.
paramUses :: Expr -> [ParamUse]
paramUses fn = unsafePerformIO $ do
  sn <- makeStableName fn
  let h = hashStableName sn
  memo <- readIORef paramUsesMemo
  case [ r | (sn', r) <- IntMap.findWithDefault [] h memo, eqStableName sn sn' ] of
    r : _ -> pure r
    [] -> do
      let (ps, body) = collectLams fn
          r = [ useOf (lamParamName p) body | p <- ps ]
      atomicModifyIORef' paramUsesMemo (\m -> (IntMap.insertWith (++) h [(sn, r)] m, ()))
      pure r
  where
    useOf p = go
      where
        is e = case e of
          Name n -> n == p
          _ -> False
        go e = case e of
          Name _ | is e -> ParamUse False 0 0 0 True
          Case sc alts | is sc ->
            let sizes = [ exprSize b | Alt _ _ b <- alts ]
                here = ParamUse False (sum sizes - maximum (0 : sizes)) 0 0 True
            in foldr plus here (map (\(Alt _ g b) -> plus (maybe none go g) (go b)) alts)
          FieldAccess sc _ | is sc -> ParamUse False 0 1 0 True
          BinOp _ l r -> plus (ParamUse False 0 0 (length (filter is [l, r])) False) (plus (go l) (go r))
          App _ _ | (hd, args) <- collectApp e, is hd -> foldr (plus . go) (ParamUse True 0 0 0 True) args
          Lam q b | lamParamName q == p -> none
                  | otherwise -> go b
          _ -> foldr (plus . go) none (exprChildren e)
    none = ParamUse False 0 0 0 False
    plus (ParamUse a c f o s) (ParamUse a' c' f' o' s') = ParamUse (a || a') (c + c') (f + f') (o + o') (s || s')

{-# NOINLINE paramUsesMemo #-}
paramUsesMemo :: IORef (IntMap.IntMap [(StableName Expr, [ParamUse])])
paramUsesMemo = unsafePerformIO (newIORef IntMap.empty)

-- | env reducing binding n, if no binding's is already: what compile-time
-- evaluation spends there is n's (a binding of a block within it is its)
owned :: Text -> Env -> Env
owned n env | T.null (envOwner env) = env { envOwner = n }
            | otherwise = env

-- | Whether code calls reflect, itself or through the functions it uses
-- (by name, or a module's by field), as they are bound in env
reflectsIn :: Env -> Expr -> Bool
reflectsIn env e0 = go Set.empty [e0]
  where
    go _ [] = False
    go seen (e : rest)
      | direct e = True
      | otherwise =
          let refs = [ (k, v) | (k, v) <- uses e, not (Set.member k seen) ]
          in go (foldr (Set.insert . fst) seen refs) (map snd refs ++ rest)
    direct e = case e of
      Builtin "reflect" -> True
      Builtin "reflectWith" -> True
      Name n -> stripShadowPrefix n `elem` ["reflect", "reflectWith"] && (isBuiltinRef env n || envLookup n env == Nothing)
      _ -> any direct (exprChildren e)
    -- (what code uses from env: a name's value, a module's field)
    uses e = [ (n, v) | n <- Set.toList (exprFreeVars e), Just v <- [envLookup n env], not (recordLike v) ]
          ++ [ (m <> "." <> fld, bindBody b) | (m, fld) <- fieldsOf e, Just r <- [envLookup m env]
             , b <- recordBinds r, bindName b == fld ]
    fieldsOf e = case e of
      FieldAccess (Name m) fld -> [(m, fld)]
      _ -> concatMap fieldsOf (exprChildren e)
    recordBinds r = case r of
      Record _ bs -> bs
      Namespace bs -> bs
      _ -> []

-- | Whether a function value is large: its code and, for a module's
-- function, the module's definitions it uses (not the rest of the module:
-- its small helpers are not large). Remembered per function value: asked
-- at each call of it.
largeFn :: Expr -> Bool
largeFn fv = unsafePerformIO $ do
  sn <- makeStableName fv
  let h = hashStableName sn
  memo <- readIORef largeFnMemo
  case [ r | (sn', r) <- IntMap.findWithDefault [] h memo, eqStableName sn sn' ] of
    r : _ -> pure r
    [] -> do
      let r = size fv > maxCompilerSize
      atomicModifyIORef' largeFnMemo (\m -> (IntMap.insertWith (++) h [(sn, r)] m, ()))
      pure r
  where
    size e = case e of
      With b bs ->
        let names = Set.fromList (map bindName bs)
            need = closureNsDeps bs (Set.intersection names (exprFreeVars b)) names
        in size b + sum [ exprSize (bindBody x) | x <- bs, bindName x `Set.member` need ]
      _ -> exprSize e

-- | Size (in nodes) from which a function given known arguments is run at
-- compile time (see largeFn)
maxCompilerSize :: Int
maxCompilerSize = 2000

{-# NOINLINE largeFnMemo #-}
largeFnMemo :: IORef (IntMap.IntMap [(StableName Expr, Bool)])
largeFnMemo = unsafePerformIO (newIORef IntMap.empty)

-- | evalConstCall, of a recursive function's call or not, by the name
-- given; callSize: how big the call is as written (its arguments)
evalConstCallAs :: Bool -> Text -> Int -> Int -> Env -> Expr -> Maybe Expr
evalConstCallAs recursive key callSize d env call = do
  let -- (reflect, in the interpreter: the function's code, reflected here)
      reflectHook mo f = pure $ do
        code <- valueToCode f
        case reflectHere d env mo code of
          r@(Record "Reflected" _) -> exprToValue r
          _ -> Nothing
  deps <- closedDeps env call
  v <- evalBudgeted recursive (not (envTried env)) (envOwner env) reflectHook key call deps
  e <- valueToCode v
  -- (a large result is kept when the call was given as much: a part of
  -- its arguments, no new constant)
  -- (a large function's result is kept only when small: what it compiled
  -- (a shader's text), not bulk data such as a mesh, which as literal code
  -- costs more to compile than to compute)
  let limit = if recursive then maxEvalResultSize else maxCallResultSize
  if sizeExceeds limit e && sizeExceeds callSize e then Nothing else Just e

-- | A value computed at compile time as code: data as literals, and a
-- function as its lambda with the values it captured put in it or bound
-- around it (the definitions it was given stay names, which the caller has
-- too). Nothing for what has no code (C values, a thunk not yet run, ...).
valueToCode :: Value -> Maybe Expr
valueToCode v0 = unsafePerformIO $ do
  counter <- newIORef (0 :: Int)
  let -- (outer: the captured values being made into code around this one:
      -- name, identity, and the name it is bound to there, which a capture
      -- of the same value here refers to: a local recursive function)
      go 0 _ _ = pure Nothing
      go k outer v = case v of
        VRec tag fs -> do
          fs' <- mapM (\(n, fv) -> fmap (mkBind n) <$> go k outer fv) fs
          pure (Record tag <$> sequence fs')
        VFun _ _ (Just (FunSrc lam lookupName)) -> do
          let names = Set.toList (exprFreeVars lam)
          locs <- mapM (\n -> (,) n <$> lookupName n) names
          caps <- sequence [ (,) n <$> forced cv | (n, Just (Just cv)) <- locs ]
          case sequence [ (,) n <$> cv | (n, cv) <- caps ] of
            Nothing -> pure Nothing
            Just caps' -> do
              -- each capture: the name bound further out, or a new one
              named <- mapM (\(n, cv) -> do
                sn <- makeStableName cv
                case [ f | (m, sn', f) <- outer, m == n, sn' == sn ] of
                  -- (a value marked runtime, the interpreter's stub of
                  -- one: its name, the binding the reducer knows it by)
                  _ | VBuiltin "runtime" _ <- cv -> pure (n, cv, n, False)
                  f : _ -> pure (n, cv, f, False)
                  [] -> do
                    i <- atomicModifyIORef' counter (\c -> (c + 1, c))
                    pure (n, cv, "_c" <> T.pack (show i) <> "_" <> n, True)) caps'
              outer' <- (++ outer) <$> sequence
                [ (\sn -> (n, sn, f)) <$> makeStableName cv | (n, cv, f, True) <- named ]
              bs <- mapM (\(_, cv, f, _) -> fmap ((,) f) <$> go (k - 1) outer' cv)
                         [ c | c@(_, _, _, True) <- named ]
              let lam' = foldl (\acc (n, _, f, _) -> substExpr n (Name f) acc) lam named
              pure (case sequence bs of
                Nothing -> Nothing
                Just [] -> Just lam'
                -- (a captured value is put in place of its name, those it
                -- names first; ones naming each other in a cycle (local
                -- recursive functions) are bound around the lambda)
                Just bs' ->
                  let here = Set.fromList (map fst bs')
                      sccs = stronglyConnComp
                        [ (b, f, Set.toList (Set.intersection here (exprFreeVars e))) | b@(f, e) <- bs' ]
                      step (x, bound) scc = case scc of
                        AcyclicSCC (f, e) ->
                          let e' = x e
                          in (\y -> substExpr f e' (x y), bound)
                        CyclicSCC cyc -> (x, bound ++ cyc)
                      (put, cyclic) = foldl step (id, []) sccs
                  in Just (if null cyclic then put lam'
                           else With (put lam') [ mkBind f (put e) | (f, e) <- cyclic ]))
        VThunk _ -> forced v >>= maybe (pure Nothing) (go k outer)
        _ -> pure (valueToExpr v)
  go (32 :: Int) [] v0
  where
    -- (a thunk already run is its value; one not run has no code here)
    forced cv = case cv of
      VThunk r -> do
        t <- readIORef r
        pure (case t of
          Forced x -> Just x
          _ -> Nothing)
      _ -> pure (Just cv)

-- | Largest literal (in nodes) a compile-time evaluation may produce; a
-- bigger value stays a computation instead of becoming a constant in the C
-- output.
maxEvalResultSize :: Int
maxEvalResultSize = 20000

-- | Largest result (in nodes) of a large non-recursive function run at
-- compile time (see evalConstCallAs)
maxCallResultSize :: Int
maxCallResultSize = 2000

-- | Constructor-like tags of record literals in an expression (not the
-- prelude's, whose fields ctorFields knows without a definition in scope)
exprRecordTags :: Expr -> Set.Set Text
exprRecordTags ex = case ex of
  Record tag _ | Just (c, _) <- T.uncons tag, isUpper c
               , not (Map.member tag preludeCtorFields) ->
    Set.insert tag (Set.unions (map exprRecordTags (exprChildren ex)))
  _ -> Set.unions (map exprRecordTags (exprChildren ex))

-- | Operators used infix that are defined as functions (&&, |>, ...);
-- exprFreeVars does not include them.
-- | Every operator an expression uses infix, builtin ones too (not a
-- module's: its code keeps the operators it was written with)
allOpNames :: Expr -> Set.Set Text
allOpNames ex = case ex of
  BinOp op l r -> Set.insert op (Set.union (allOpNames l) (allOpNames r))
  Namespace _ -> Set.empty
  _ -> Set.unions (map allOpNames (exprChildren ex))

exprOpNames :: Expr -> Set.Set Text
exprOpNames ex = case ex of
  BinOp op l r | op `notElem` binopNames -> Set.insert op (Set.union (exprOpNames l) (exprOpNames r))
  _ -> Set.unions (map exprOpNames (exprChildren ex))

-- | The env definitions an expression needs, ordered so that each comes
-- after the ones it uses; Nothing when one is unknown or unsuitable.
closedDeps :: Env -> Expr -> Maybe [Binding]
closedDeps env e0
  | not (evaluable e0) = Nothing
  | otherwise = ordered <$> go (namesIn e0) Set.empty []
  where
    -- (each before what uses it: the interpreter sets a block's bindings up
    -- in order, and one that is not a function, a module's record, reads
    -- the names it holds as it is made)
    ordered bs =
      let names = Set.fromList (map bindName bs)
      in concatMap flat (stronglyConnComp
           [ (b, bindName b, filter (`Set.member` names) (namesIn (bindBody b))) | b <- bs ])
    flat c = case c of
      AcyclicSCC b -> [b]
      CyclicSCC cs -> cs
    -- free variables, and operators defined as functions (&&, |>, ...)
    namesIn ex = Set.toList (exprFreeVars ex) ++ Set.toList (exprOpNames ex)
    go [] _ acc = Just acc
    go (v : rest) seen acc
      | v `Set.member` seen = go rest seen acc
      | Set.size seen > 4000 = Nothing
      | v == "world" || envIsImpure v env = Nothing
      | otherwise = case envLookup v env of
          Nothing
            | Just _ <- lookupPrim (stripShadowPrefix v) -> go rest (Set.insert v seen) acc
            | isConstructor v -> go rest (Set.insert v seen) acc
            -- (reflect: the interpreter asks the reducer)
            | stripShadowPrefix v `elem` ["reflect", "reflectWith"] -> go rest (Set.insert v seen) acc
            | otherwise -> Nothing
          Just (Name m) | m == v -> Nothing           -- a runtime variable
          Just (Builtin b)
            | Just _ <- lookupPrim b -> go rest (Set.insert v seen) (mkBind v (Builtin b) : acc)
            | otherwise -> Nothing
          Just val
            | not (evaluable val) -> Nothing
            | otherwise -> go (namesIn val ++ rest) (Set.insert v seen)
                              (acc ++ [mkBind v val])
    isConstructor n = case T.uncons n of
      Just (c, _) -> isUpper c
      Nothing -> False
    -- What the interpreter runs the same way the compiled program would:
    -- no C calls, imports, quoting (a quoted expression is data at compile
    -- time) or splices of anything but a quoted parameter.
    evaluable ex = case ex of
      CFunction {} -> False
      Import _ -> False
      Quote _ -> False
      Splice (Name _) -> True
      Splice _ -> False
      -- (the interpreter delays a thunk as the program would: par's halves)
      Thunk b -> evaluable b
      _ -> all evaluable (exprChildren ex)

-- | The work compile-time evaluation may do, as allocation (bytes): the
-- same on every run, unlike time, so compilation stays deterministic.
-- One call of a recursive function (the reducer meets its calls again as
-- it unrolls it); one call of a large function (a compiler run on a
-- constant: a shader from its function); all of a binding's calls (each
-- binding of a block, a module's or the program's, has its own: what one
-- spends does not decide another's, so the order bindings are reduced in
-- does not either); and all of them, a backstop. MILANG_COMPILE_EFFORT
-- scales them all (1 by default; 0 turns compile-time evaluation off, as
-- MILANG_NO_CONST_EVAL=1 does). They bound work, not what is made: the
-- reducer's own limits (inlining, unrolling) shape the program and are
-- not scaled.
-- (Allocation is cheap: the interpreter allocates gigabytes a second, and
-- a large shader's compiler, run here, allocates several. Left to the
-- program, the same work is slower, both to reduce and when it runs.)
evalCallBudget, evalLargeCallBudget, evalBindingBudget, evalTotalBudget :: Int64
evalCallBudget = scaled (400 * mib)
evalLargeCallBudget = scaled (16 * gib)
evalBindingBudget = scaled (64 * gib)
evalTotalBudget = scaled (256 * gib)

mib, gib :: Int64
mib = 1024 * 1024
gib = 1024 * mib

scaled :: Int64 -> Int64
scaled n = round (fromIntegral n * evalEffort)

-- | MILANG_COMPILE_EFFORT (a number, 1 by default)
{-# NOINLINE evalEffort #-}
evalEffort :: Double
evalEffort = unsafePerformIO $ do
  v <- lookupEnv "MILANG_COMPILE_EFFORT"
  pure (maybe 1 (\x -> maybe 1 (max 0) (readMaybe x)) v)

-- MILANG_NO_CONST_EVAL=1 turns compile-time evaluation off (the reducer
-- then folds on its own), for debugging and comparing results.
{-# NOINLINE evalOff #-}
evalOff :: Bool
evalOff = unsafePerformIO (maybe False (`notElem` ["", "0"]) <$> lookupEnv "MILANG_NO_CONST_EVAL")
  || evalEffort <= 0

-- | What each binding (by name) has spent, and all of them
{-# NOINLINE evalSpent #-}
evalSpent :: IORef (Map.Map Text Int64, Int64)
evalSpent = unsafePerformIO (newIORef (Map.empty, 0))

-- | Functions whose evaluation ran out of budget, in a binding: the
-- reducer's own unrolling of such a call reaches the same function with
-- nearly the same arguments, and trying again each step would only spend
-- the budget.
{-# NOINLINE evalTooBig #-}
evalTooBig :: IORef (Set.Set (Text, Text))
evalTooBig = unsafePerformIO (newIORef Set.empty)

-- | Results of earlier evaluations, by the closed expression: the reducer
-- may reduce the same call more than once.
{-# NOINLINE evalMemo #-}
-- Keyed by the call's text; each entry also keeps the definitions the call
-- used, compared structurally on lookup, since the same text can name
-- different definitions in different scopes. The same call is often
-- reduced many times, and the definitions it needs (e.g. a whole parser)
-- are too large to print into the key.
evalMemo :: IORef (Map.Map String [([(Text, Expr)], Maybe Value)])
evalMemo = unsafePerformIO (newIORef Map.empty)

-- | Why a call was not run to its end at compile time
data Short = ShortCall | ShortBinding | ShortTotal
  deriving (Eq, Show, Generic)

{-# NOINLINE evalBudgeted #-}
evalBudgeted :: Bool -> Bool -> Text -> (Maybe Value -> Value -> IO (Maybe Value)) -> Text -> Expr -> [Binding] -> Maybe Value
evalBudgeted recursive note owner hook key call deps
  -- (printing a large expression can cost far more than evaluating it:
  -- reduced expressions share subtrees, which show expands)
  | sizeExceeds 2000 call = unsafePerformIO (fst <$> evalFresh recursive note owner hook key whole)
  | otherwise = unsafePerformIO $ do
  let k = show call
      ds = [(bindName b, bindBody b) | b <- deps]
  memo <- readIORef evalMemo
  case [r | (ds', r) <- Map.findWithDefault [] k memo, sameDeps ds ds'] of
    r : _ -> pure r
    [] -> do
      (r, short) <- evalFresh recursive note owner hook key whole
      -- (not a call stopped for what its binding, or all, had left: in
      -- another binding it may run to its end)
      unless (short `elem` [Just ShortBinding, Just ShortTotal]) $
        atomicModifyIORef' evalMemo (\m -> (Map.insertWith (++) k [(ds, r)] m, ()))
      pure r
  where
    -- (always a block: its frame is the one closures' definitions are in,
    -- see FunSrc)
    whole = With call deps
    -- (== fails on a NaN literal, which equals itself in text)
    sameDeps xs ys = length xs == length ys
      && and (zipWith (\(n, a) (m, b) -> n == m && (a == b || show a == show b)) xs ys)

-- | Whether a call (as evalBudgeted makes it: the call with its deps
-- around it) is given a function: a fold over a list known at compile
-- time, whose step may be a compiler's run (a kernel built for each entry)
-- has the budget of a large function's call. Its work is bounded by the
-- list, in the program; a recursion on numbers alone (range 0 n) may not
-- be, and keeps a recursive call's.
givenFunction :: Expr -> Bool
givenFunction (With call deps) = any fn (spineArgs call)
  where
    fn a = case a of
      Lam _ _ -> True
      With (Lam _ _) _ -> True
      Name n -> maybe False (\b -> null (bindParams b) && isLamValue (bindBody b) || not (null (bindParams b)))
                  (lookup n [ (bindName b, b) | b <- deps ])
      _ -> False
    spineArgs (App f x) = x : spineArgs f
    spineArgs _ = []
givenFunction _ = False

-- (recursive: whether the call is a recursive function's, which the
-- reducer's unrolling meets again with nearly the same arguments: one that
-- ran out of budget is not tried again in that binding)
-- (owner: the binding whose reduction made the call)
evalFresh :: Bool -> Bool -> Text -> (Maybe Value -> Value -> IO (Maybe Value)) -> Text -> Expr -> IO (Maybe Value, Maybe Short)
evalFresh recursive note owner hook key e = do
  (spent, total) <- readIORef evalSpent
  tooBig <- readIORef evalTooBig
  let callCap = if recursive && not (givenFunction e) then evalCallBudget else evalLargeCallBudget
      bindingLeft = evalBindingBudget - Map.findWithDefault 0 owner spent
      totalLeft = evalTotalBudget - total
      budget = minimum [callCap, bindingLeft, totalLeft]
      -- (what limited the budget, should the call run out)
      limit | totalLeft <= min callCap bindingLeft = ShortTotal
            | bindingLeft <= callCap = ShortBinding
            | otherwise = ShortCall
      -- (a large function's call not run for the budget is left to the
      -- program: noted, to warn of it)
      outOfBudget why = unless (recursive || not note || key == "" || evalOff) $
        atomicModifyIORef' evalOverBudget (\x -> ((key, why) : x, ()))
  if evalOff then pure (Nothing, Nothing)
  else if budget <= 0 then outOfBudget limit >> pure (Nothing, Just limit)
  else if recursive && (owner, key) `Set.member` tooBig then pure (Nothing, Just ShortCall)
  else do
    (r, used, exhausted, failure, stopped) <- evalClosed budget hook e
    atomicModifyIORef' evalSpent (\(m, t) -> ((Map.insertWith (+) owner used m, t + used), ()))
    noteExplain owner (ExplainEval key used (isJust r))
    dbg <- lookupEnv "MILANG_DEBUG_CONST_EVAL"
    case dbg of
      Just v | v `notElem` ["", "0"] ->
        hPutStrLn stderr ("const eval " ++ T.unpack key ++ " (in " ++ T.unpack owner ++ "): "
                          ++ maybe ("failed (" ++ T.unpack stopped ++ ")") (const "ok") r
                          ++ ", " ++ show (used `div` 1024) ++ " KiB of " ++ show (budget `div` 1024))
      _ -> pure ()
    case r of
      Nothing | exhausted, recursive, key /= "", limit == ShortCall ->
        atomicModifyIORef' evalTooBig (\x -> (Set.insert (owner, key) x, ()))
      Nothing | exhausted -> outOfBudget limit
      _ -> pure ()
    -- (a function given known arguments that fails with the program's
    -- error, a shader compiler refusing its function, fails so when the
    -- program runs that call: noted, to warn of it)
    case failure of
      Just msg | note, key /= "" ->
        atomicModifyIORef' evalFailures (\x -> ((key, msg) : x, ()))
      _ -> pure ()
    pure (r, if isNothing r && exhausted then Just limit else Nothing)

-- | Calls run at compile time that failed with the program's error: the
-- function called and the error (see evalFresh)
{-# NOINLINE evalFailures #-}
evalFailures :: IORef [(Text, Text)]
evalFailures = unsafePerformIO (newIORef [])

-- | The failures noted since the last call, each once, oldest first
takeEvalFailures :: IO [(Text, Text)]
takeEvalFailures = nub . reverse <$> atomicModifyIORef' evalFailures (\x -> ([], x))

-- | Large functions' calls given known arguments that ran out of budget
-- (see evalFresh): the functions called, and why
{-# NOINLINE evalOverBudget #-}
evalOverBudget :: IORef [(Text, Short)]
evalOverBudget = unsafePerformIO (newIORef [])

-- | Those noted since the last call, each once, oldest first: the
-- function called, and what was spent (a call's budget, its binding's or
-- all), as text
takeEvalOverBudget :: IO [(Text, Text)]
takeEvalOverBudget = do
  ks <- reverse <$> atomicModifyIORef' evalOverBudget (\x -> ([], x))
  pure (nubBy (\a b -> fst a == fst b) [ (k, why w) | (k, w) <- ks ])
  where
    why w = T.pack $ case w of
      ShortCall -> "it needs more than the " ++ allocSize evalLargeCallBudget ++ " of allocation a call may use there"
      ShortBinding -> "its binding's " ++ allocSize evalBindingBudget ++ " of compile-time work are spent"
      ShortTotal -> "the compilation's " ++ allocSize evalTotalBudget ++ " of compile-time work are spent"

-- | An allocation, as a message says it: 16 GiB, 163 MiB
allocSize :: Int64 -> String
allocSize n | n >= gib = show (n `div` gib) ++ " GiB"
            | otherwise = show (n `div` mib) ++ " MiB"

recordLike :: Expr -> Bool
recordLike (Record _ _) = True
recordLike (Namespace _) = True
recordLike _ = False

-- | Fields of the prelude's constructors with fields (List, Maybe, Result)
preludeCtorFields :: Map.Map Text [Text]
preludeCtorFields = Map.fromList
  [("Cons", ["head", "tail"]), ("Just", ["val"]), ("Ok", ["value"]), ("Err", ["msg"])]

-- | The fields of a constructor in scope (Just -> ["val"]), if tag names one.
-- The prelude's are known even before their definitions are in scope.
ctorFields :: Env -> Text -> Maybe [Text]
ctorFields env tag
  | Just (c, _) <- T.uncons tag, isUpper c
  , Just v <- envLookup tag env
  , (_, Record tag' fs) <- collectLams (unwrapWith v)
  , tag' == tag = Just (map bindName fs)
  | Nothing <- envLookup tag env = Map.lookup tag preludeCtorFields
  | otherwise = Nothing
  where unwrapWith (With e _) = unwrapWith e
        unwrapWith e = e

-- | A module's bindings as its loading reduced them, marked so (a private
-- doc binding, which reduction and code generation pass over)
-- | Resolves an import the program computed: where it is written (the
-- file), its path, and its options as data. Set by Main (setImportHook).
type ImportHook = Text -> Text -> [Binding] -> IO Expr

{-# NOINLINE importHookRef #-}
importHookRef :: IORef (Maybe ImportHook)
importHookRef = unsafePerformIO (newIORef Nothing)

setImportHook :: ImportHook -> IO ()
setImportHook h = writeIORef importHookRef (Just h)

{-# NOINLINE runImportHook #-}
runImportHook :: Text -> Text -> [Binding] -> Expr
runImportHook at path opts = unsafePerformIO $ do
  h <- readIORef importHookRef
  case h of
    Just f -> f at path opts
    Nothing -> pure (Error ("import " <> T.pack (show path) <> ": imports are not resolved here"))

-- | An import's options, once each is data known at compile time (a
-- string, number, list of them, or a Bool), as the resolver reads them:
-- lists as ListLit, True/False as 1/0. annotate, a function, is kept as
-- it is. Nothing while any is not known yet.
importOptions :: Int -> Env -> Expr -> Maybe [Binding]
importOptions d env o = case o of
  Record _ bs -> mapM opt bs
  -- (with definitions around it, the helpers an annotate function uses:
  -- each field with those it uses)
  With (Record _ bs) ws | all (\b -> bindDomain b `elem` [Value, Lazy]) ws ->
    let names = Set.fromList (map bindName ws)
        around v = let need = closureNsDeps ws (exprFreeVars v) names
                       kept = [ w | w <- ws, bindName w `Set.member` need ]
                   in if null kept then v else With v kept
    in mapM (\b -> opt (b { bindBody = around (bindBody b) })) bs
  _ -> Nothing
  where
    opt b | bindName b == "annotate" = Just b
          | otherwise = (\v -> b { bindBody = v }) <$> dat (forceThunk d env (bindBody b))
    dat v = case v of
      StringLit _ -> Just v
      IntLit _ -> Just v
      FloatLit _ -> Just v
      ListLit es -> ListLit <$> mapM (dat . forceThunk d env) es
      Record "Nil" [] -> Just (ListLit [])
      Record "Cons" [h, t] -> do
        h' <- dat (forceThunk d env (bindBody h))
        t' <- dat (forceThunk d env (bindBody t))
        case t' of
          ListLit es -> Just (ListLit (h' : es))
          _ -> Nothing
      Record "True" [] -> Just (IntLit 1)
      Record "False" [] -> Just (IntLit 0)
      _ -> Nothing

-- | A module marked reduced when it was loaded, the mark naming where it
-- was loaded from (what the module's functions are named for, moved out
-- of it: see hoistModules)
markReduced :: Text -> Expr -> Expr
markReduced from (Namespace bs)
  | not (any isReducedMarker bs) = Namespace (bs ++ [Binding Doc reducedMarkerName [] (StringLit from) Nothing])
markReduced _ e = e

reducedMarkerName :: Text
reducedMarkerName = "__reduced__"

isReducedMarker :: Binding -> Bool
isReducedMarker b = bindDomain b == Doc && bindName b == reducedMarkerName

-- | A program's library code that main cannot reach, left out before the
-- program is reduced: the functions hoisted out of its modules, and the
-- members of its modules, that nothing reached from the program's own
-- bindings (and the prelude's) names. Everything ends up in the one
-- program, so code nothing calls has no reason to be reduced. (Only for a
-- program whose main is a function: another prints its bindings, modules
-- and all. A module used other than as m.field, or code building names
-- from data, quoted code and splices, keeps all of its scope.)
pruneUnreached :: [Binding] -> [Binding]
pruneUnreached bs
  | not (any isMainFn bs) = bs
  | otherwise = case reach roots (Set.empty, Map.empty, Set.empty) of
      Nothing -> bs
      Just (tops, mems, wholes) ->
        let keepTop b
              | isLibName (bindName b) = bindName b `Set.member` tops
              | otherwise = True
            keepMem m d = isReducedMarker d || ctorLike (bindName d) || m `Set.member` wholes
              || bindName d `Set.member` Map.findWithDefault Set.empty m mems
              || (not (isVal d) && not (bindName d `Set.member` memberValueNames m))
            pruneMod b = case bindBody b of
              Namespace ns | isVal b, Map.member (bindName b) modules ->
                b { bindBody = Namespace (filter (keepMem (bindName b)) ns) }
              _ -> b
        in map pruneMod (filter keepTop bs)
  where
    isVal b = bindDomain b `elem` [Value, Lazy]
    isMainFn b = bindName b == "main" && bindDomain b == Value
      && (not (null (bindParams b)) || case bindBody b of { Lam _ _ -> True; _ -> False })
    -- (the functions hoistModules moved out of modules, and modules moved
    -- out of modules)
    isLibName n = "_M_" `T.isInfixOf` n && "_S" `T.isPrefixOf` n
    ctorLike n = maybe False (isUpper . fst) (T.uncons n)
    isUnion ns = not (null ns) && all (ctorLike . bindName) ns
    modules = Map.fromList [ (bindName b, ns) | b <- bs, isVal b, null (bindParams b)
                           , Namespace ns <- [bindBody b], not (isUnion ns) ]
    memberValueNames m = Set.fromList [ bindName d | d <- Map.findWithDefault [] m modules, isVal d ]
    topValues = Map.fromListWith (flip (++)) [ (bindName b, [b]) | b <- bs, isVal b ]
    -- (the prelude's bindings are all kept, and followed only where
    -- something reached uses them)
    -- (and a module's statements, _ = require ..., which nothing names
    -- but which must still run, or fail the build)
    roots = [ Left (bindName b) | b <- bs, isVal b
            , not (isLibName (bindName b)) || isStmt (libBase (bindName b))
            , not (Map.member (bindName b) modules), not (isPreludePos (bindPos b)) ]
         ++ [ Right (m, d) | (m, ns) <- Map.toList modules, d <- ns, isVal d
                           , ctorLike (bindName d) || isStmt (bindName d) ]
    isStmt n = n == "_" || "_stmt" `T.isPrefixOf` n
    libBase n = snd (T.breakOnEnd "_M_" n)
    -- Left n: a top-level name; Right (m, d): module m's binding d
    reach [] st = Just st
    reach (item : rest) st@(tops, mems, wholes) = case item of
      Left n
        | n `Set.member` tops -> reach rest st
        | Map.member n modules -> reach (wholeOf n ++ rest) (Set.insert n tops, mems, Set.insert n wholes)
        | otherwise -> case Map.lookup n topValues of
            Nothing -> reach rest (Set.insert n tops, mems, wholes)
            Just defs -> do
              more <- concat <$> mapM (refsIn Nothing) defs
              reach (more ++ rest) (Set.insert n tops, mems, wholes)
      Right (m, d)
        | bindName d `Set.member` Map.findWithDefault Set.empty m mems -> reach rest st
        | otherwise -> do
            more <- refsIn (Just m) d
            -- (the module is reached too: one moved out of another module
            -- is a top-level binding of its own, kept only if reached)
            reach (more ++ rest) (Set.insert m tops, Map.insertWith Set.union m (Set.singleton (bindName d)) mems, wholes)
    wholeOf m = [ Right (m, d) | d <- Map.findWithDefault [] m modules, isVal d ]
    membersNamed m n = [ Right (m, d) | d <- Map.findWithDefault [] m modules, isVal d, bindName d == n ]
    -- what a binding's code names: Nothing when it names things in ways
    -- not followed here (code as data)
    refsIn scope d =
      let e = wrapLambda (bindParams d) (bindBody d)
          names = Set.unions [exprFreeVars e, allOpNames e, exprRecordTags e, patTags e]
          inScope n = case scope of
            Just m -> n `Set.member` memberValueNames m
            Nothing -> False
          ref n
            | inScope n, Just m <- scope = membersNamed m n
            | Map.member n modules, not (n `Set.member` bareNames e) = []
            | otherwise = [Left n]
          -- (a field the module has not: all of it, for the error's
          -- suggestions)
          fieldRefs = [ item | (x, f) <- Set.toList (fieldUses e), not (inScope x), Map.member x modules
                             , item <- case membersNamed x f of
                                         [] -> wholeOf x
                                         ms -> ms ]
      in if codeAsData e
           then case scope of
                  Just m -> Just (wholeOf m ++ concatMap ref (Set.toList names))
                  Nothing -> Nothing
           else Just (concatMap ref (Set.toList names) ++ fieldRefs)
    patTags e = Set.fromList [ t | Case _ alts <- universeE e, Alt p _ _ <- alts, t <- tagsOf p ]
    tagsOf p = case p of
      PRec t fs -> t : concatMap (tagsOf . snd) fs
      PList ps _ -> concatMap tagsOf ps
      _ -> []
    -- (names used other than as name.field)
    bareNames e = case e of
      FieldAccess (Name _) _ -> Set.empty
      Name n -> Set.singleton n
      _ -> Set.unions (map bareNames (exprChildren e))
    fieldUses e = case e of
      FieldAccess (Name x) f -> Set.singleton (x, f)
      _ -> Set.unions (map fieldUses (exprChildren e))
    -- (a quoted parameter spliced, $t in if, is the argument as written;
    -- quoted code's names are among its free names)
    codeAsData e = case e of
      Splice (Name _) -> False
      Splice _ -> True
      Record "Var" _ -> True
      _ -> any codeAsData (exprChildren e)
    universeE e = e : concatMap universeE (exprChildren e)

-- | The mark hoistModules leaves on a function it moved out of a module
-- reduced when it was loaded
isReducedMarker' :: Binding -> Bool
isReducedMarker' b = bindDomain b == Doc && bindBody b == StringLit reducedMarkerName

-- | A binding whose value is a block that binds the binding's own name
-- again (an open operator's { (+) = ...; ... }): that inner name renamed.
unshadowSelf :: Binding -> Binding
unshadowSelf b = case bindBody b of
  With body inner | any ((== n) . bindName) inner ->
    let fresh = freshName n (exprAllVars (bindBody b))
        ren = substExpr n (Name fresh)
    in b { bindBody = With (ren body)
             [ ib { bindName = if bindName ib == n then fresh else bindName ib
                  , bindBody = ren (bindBody ib) } | ib <- inner ] }
  _ -> b
  where n = bindName b

-- | Bindings in the order they can be assigned: a value (not a function)
-- after the bindings it uses as it is made, those it names and, through
-- the functions it names (they may be called then), theirs; otherwise as
-- written. A function needs nothing before it: it runs when called. (A
-- cycle keeps the order it is written in.) The reducer gives the program's
-- bindings in the order their source needs, but what it makes of them may
-- name another: init = (shapes = [shapeOf 1]) becomes (shapes = [cube])
-- where cube = shapeOf 1 comes later.
initOrder :: (x -> Binding) -> [x] -> [x]
initOrder bindOf xs
  -- (a block defining a name twice keeps its order: a line between the two
  -- means the first, the lines after the second)
  | length valueNames /= Set.size (Set.fromList valueNames) = xs
  | otherwise = map snd (reverse (snd (foldl (visit Set.empty) (Set.empty, []) indexed)))
  where
    indexed = zip [0 :: Int ..] xs
    -- (values only: a name's type and documentation are bindings of it too)
    valueNames = [ bindName b | x <- xs, let b = bindOf x, bindDomain b `elem` [Value, Lazy] ]
    lamOf b = if null (bindParams b) then bindBody b else foldr Lam (bindBody b) (bindParams b)
    isFn b = case lamOf b of
      Lam _ _ -> True
      _ -> False
    meaning = Map.fromList [ (bindName b, i) | (i, x) <- indexed, let b = bindOf x, bindDomain b `elem` [Value, Lazy] ]
    fnFvs = Map.fromList [ (bindName b, exprFreeVars (lamOf b)) | (_, x) <- indexed, let b = bindOf x, isFn b ]
    byIndex = Map.fromList indexed
    -- (what a value uses as it is made: the functions looked into once)
    uses b
      | isFn b = []
      | otherwise = Set.toList (go Set.empty (Set.toList (exprFreeVars (lamOf b))) Set.empty)
      where
        go _ [] acc = acc
        go seen (n : ns) acc
          | Set.member n seen || n == bindName b = go seen ns acc
          | Just i <- Map.lookup n meaning =
              go (Set.insert n seen) (maybe [] Set.toList (Map.lookup n fnFvs) ++ ns) (Set.insert i acc)
          | otherwise = go (Set.insert n seen) ns acc
    visit path st@(done, out) (i, x)
      | Set.member i done || Set.member i path = st
      | otherwise =
          let deps = [ (k, byIndex Map.! k) | k <- uses (bindOf x), k /= i ]
              (done', out') = foldl (visit (Set.insert i path)) st deps
          in if Set.member i done' then (done', out') else (Set.insert i done', (i, x) : out')

-- | The program's bindings in the order they can be made (see initOrder)
orderProgram :: Expr -> Expr
orderProgram e = case e of
  Namespace bs -> Namespace (initOrder id bs)
  _ -> e
