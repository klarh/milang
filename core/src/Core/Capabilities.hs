{-# LANGUAGE OverloadedStrings #-}
-- | Capabilities followed as values (the :~ check).
--
-- A capability is a path into main's world: world itself is [], world.fs
-- is ["fs"], world.fs.write.remove is ["fs", "write", "remove"]. The
-- analysis runs main with world as a capability and follows where
-- capabilities go: through parameters, aliases, records, lists and
-- closures, whatever they are named. Calling one (a leaf of world, such as
-- world.io.println) is its effect. A function is analysed at each call with
-- what it is given there, so `scan w dir = w.fs.write.remove dir` called as
-- `scan world "x"` removes files, and `killer fsw p = fsw.remove p` called
-- as `killer world.fs.write "x"` does too.
--
-- Effects go up: a call's effects are its caller's. A function declared
-- :~ [...] that does more, with what it is given, is an error where it is
-- called; and where it is defined, given world for a parameter named world
-- and nothing for the others (so a declared function is checked even if
-- nothing calls it).
--
-- A capability given to something the analysis cannot follow (a builtin, a
-- C function, or an effect such as task.spawn) counts as everything under
-- it; a closure given to one is analysed as if called. So the analysis may
-- report more than a program does, never less.
module Core.Capabilities
  ( CapContext(..)
  , CapIssue(..)
  , capabilityIssues
  ) where

import Control.Monad (foldM, forM, forM_)
import Control.Monad.State.Strict
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as B16
import qualified Data.Text.Encoding as TE

import Core.Syntax
import System.IO.Unsafe (unsafePerformIO)
import System.Mem.StableName (StableName, hashStableName, makeStableName)

type Effects = Set.Set Text
type Path = [Text]

data CapContext = CapContext
  { ccCapabilities :: [(Path, Effects)]  -- ^ world's leaves and their effects
  , ccGlobal :: Text -> Maybe Expr       -- ^ names bound outside the program (the prelude)
  , ccResolve :: Expr -> Effects         -- ^ a :~ annotation's effects
  }

-- | A problem found: where, the name it is reported under, the message
data CapIssue = CapIssue (Maybe SrcPos) Text Text

-- | What a value is, as far as capabilities go
data AVal
  = ACap Path                 -- ^ main's world, at this path
  | ARec [(Text, AVal)] !Text -- ^ a record (or a list: Cons with head and
                              -- tail), and its signature
  | AClo Clo                  -- ^ a function
  | AUnion [AVal] !Text       -- ^ one of these, and its signature
  | ANone                     -- ^ holds no capability

data Clo = Clo
  { cloId :: Text             -- ^ identity (for the memo of analyses): its
                              -- code and what it captures
  , cloName :: Maybe Text
  , cloDecl :: Maybe Effects  -- ^ its :~ declaration
  , cloParams :: [Text]       -- ^ all its parameters
  , cloRemaining :: [Text]    -- ^ those not yet given
  , cloSigs :: [Text]         -- ^ what it was given (signatures)
  , cloBody :: Expr
  , cloEnv :: Env
  }

-- | A name's value: known, or a binding of a block, worked out when needed
data Slot = SVal AVal | SLazy Int Expr Env

type Env = Map.Map Text Slot

data St = St
  { stNext :: !Int
  , stSlots :: Map.Map Int (AVal, Effects)
  , stSlotBusy :: Set.Set Int
  , stMemo :: Map.Map (Text, [Text]) (AVal, Effects)
  , stBusy :: Set.Set (Text, [Text])
  , stDepth :: !Int
  , stPos :: Maybe SrcPos
  , stName :: Text
  , stGlobals :: Map.Map Text AVal
  , stIssues :: [CapIssue]
  , stSites :: Map.Map Int [(StableName Expr, Int)]  -- ^ code, numbered
  , stNames :: Map.Map Int (Set.Set Text)            -- ^ the names code mentions
  , stIntern :: Map.Map Text Int                     -- ^ closure identities, numbered
  , stEscaped :: Map.Map Text Effects                -- ^ escape of records, by signature
  }

type M = State St

maxDepth :: Int
maxDepth = 120

-- | The problems in a program's top-level bindings: main run with world,
-- and each declared function checked where it is defined.
capabilityIssues :: CapContext -> [Binding] -> [CapIssue]
capabilityIssues cx bindings =
  let st0 = St 0 Map.empty Set.empty Map.empty Set.empty 0 Nothing "" Map.empty [] Map.empty Map.empty Map.empty Map.empty
      run = do
        (env, _) <- evalBlock cx Map.empty bindings
        forM_ ["main", "_main"] $ \m -> case Map.lookup m env of
          Just (SVal (AClo c)) | not (null (cloParams c)) -> do
            modify (\s -> s { stName = m })
            setPos (posOf m)
            _ <- apply cx (AClo c) (ACap [] : map (const ANone) (drop 1 (cloParams c)))
            pure ()
          _ -> pure ()
      posOf m = case [bindPos b | b <- bindings, bindName b == m, bindDomain b == Value] of
        (p:_) -> p
        [] -> Nothing
      st = execState run st0
  in dedupe (reverse (stIssues st))
  where
    dedupe = nubBy' (\(CapIssue p n m) -> (fmap show p, n, m))
    nubBy' k xs = go Set.empty xs
      where go _ [] = []
            go seen (x:rest) | k x `Set.member` seen = go seen rest
                             | otherwise = x : go (Set.insert (k x) seen) rest

-- ── World's shape ───────────────────────────────────────────────

leaves :: CapContext -> Map.Map Path Effects
leaves cx = Map.fromList (ccCapabilities cx)

-- (the paths that are records: world, world.fs, world.fs.read, ...)
records :: CapContext -> Set.Set Path
records cx = Set.fromList [ take k p | (p, _) <- ccCapabilities cx, k <- [0 .. length p - 1] ]

-- | Everything a capability at this path can do
under :: CapContext -> Path -> Effects
under cx p = Set.unions [ e | (q, e) <- ccCapabilities cx, p `isPrefixOf` q ]

-- ── Values ──────────────────────────────────────────────────────

union :: [AVal] -> AVal
union vs = case dedupe (concatMap flat vs) of
  [] -> ANone
  [v] -> v
  ws -> AUnion ws (digest ("U" : map sig ws))
  where flat (AUnion xs _) = concatMap flat xs
        flat ANone = []
        flat v = [v]
        dedupe = go Set.empty
          where go _ [] = []
                go seen (x:rest) | sig x `Set.member` seen = go seen rest
                                 | otherwise = x : go (Set.insert (sig x) seen) rest

-- | A record, or nothing when none of its fields holds a capability or a
-- function (plain data: a tree of numbers is followed no further)
record :: [(Text, AVal)] -> AVal
record fs = case [ f | f@(_, v) <- fs, not (isNone v) ] of
  [] -> ANone
  fs' -> ARec fs' (digest ("R" : concat [ [f, sig v] | (f, v) <- fs' ]))
  where isNone ANone = True
        isNone _ = False

-- | A description of a value, for the memo (whole: two values described
-- alike must do the same)
sig :: AVal -> Text
sig (ACap p) = "C" <> T.intercalate "." p
sig ANone = "_"
sig (AClo c) = "F" <> cloId c <> "(" <> T.intercalate "," (cloSigs c) <> ")"
sig (ARec _ d) = d
sig (AUnion _ d) = d

-- | A record's or union's signature, from its parts' (made once, when it is:
-- written out whole, values that share parts would be exponentially long)
digest :: [Text] -> Text
digest parts = "#" <> TE.decodeLatin1 (B16.encode (BS.take 16 (SHA256.hash
  (TE.encodeUtf8 (T.intercalate "\0" parts)))))

-- ── Closures ────────────────────────────────────────────────────

-- A closure is known by its code and by what it captures, so a function
-- made again with the same (an iterator's rest, a recursive helper's
-- lambda) is the same, and its analysis is not repeated: without this,
-- an infinite lazy structure unfolds until the depth limit.

stableOf :: Expr -> StableName Expr
stableOf e = unsafePerformIO (makeStableName $! e)
{-# NOINLINE stableOf #-}

-- | A number for a piece of code: the same expression (in memory), the same
-- number
siteOf :: Expr -> M Int
siteOf e = do
  let sn = stableOf e
      h = hashStableName sn
  bucket <- gets (Map.findWithDefault [] h . stSites)
  case lookup sn bucket of
    Just i -> pure i
    Nothing -> do
      i <- fresh
      modify (\st -> st { stSites = Map.insert h ((sn, i) : bucket) (stSites st) })
      pure i

-- | The names code mentions (a superset of those it uses from outside)
namesAt :: Int -> Expr -> M (Set.Set Text)
namesAt site e = do
  cached <- gets (Map.lookup site . stNames)
  case cached of
    Just ns -> pure ns
    Nothing -> do
      let ns = go e
      modify (\st -> st { stNames = Map.insert site ns (stNames st) })
      pure ns
  where
    go (Name n) = Set.singleton n
    go (BinOp op l r) = Set.insert op (Set.union (go l) (go r))
    go x = Set.unions (map go (exprChildren x))

-- | What these names hold here (the ones bound in the program)
captured :: CapContext -> Env -> Set.Set Text -> M Text
captured cx env names = do
  parts <- forM (Set.toList names) $ \n -> case Map.lookup n env of
    Nothing -> pure Nothing
    Just (SVal v) -> pure (Just (n <> "=" <> sig v))
    Just (SLazy i e benv) -> do
      busy <- gets (Set.member i . stSlotBusy)
      if busy
        then do k <- fresh; pure (Just (n <> "=?" <> T.pack (show k)))  -- (not yet known: unique)
        else do (v, _) <- forceSlot cx i e benv; pure (Just (n <> "=" <> sig v))
  pure (T.intercalate ";" (catMaybes parts))

-- | A closure's identity from its code and what it captures
identity :: Int -> Text -> M Text
identity site cap = do
  let k = T.pack (show site) <> "|" <> cap
  known <- gets (Map.lookup k . stIntern)
  case known of
    Just i -> pure ("c" <> T.pack (show i))
    Nothing -> do
      i <- fresh
      modify (\st -> st { stIntern = Map.insert k i (stIntern st) })
      pure ("c" <> T.pack (show i))

mkClo :: CapContext -> Env -> Maybe Text -> [Text] -> Expr -> M Clo
mkClo cx env name ps body = do
  site <- siteOf body
  ns <- namesAt site body
  cap <- captured cx env ns
  i <- identity site cap
  pure (Clo i name Nothing ps ps [] body env)

fresh :: M Int
fresh = state (\s -> (stNext s, s { stNext = stNext s + 1 }))

setPos :: Maybe SrcPos -> M ()
setPos Nothing = pure ()
setPos p = modify (\s -> s { stPos = p })

-- | Run with this position (a statement's), then restore the one before
withPos :: Maybe SrcPos -> M a -> M a
withPos p act = do
  old <- gets stPos
  setPos p
  r <- act
  modify (\s -> s { stPos = old })
  pure r

-- | A field of a value
fieldOf :: CapContext -> AVal -> Text -> AVal
fieldOf cx v f = case v of
  ACap p | Map.member q (leaves cx) || Set.member q (records cx) -> ACap q
         | otherwise -> ANone
    where q = p ++ [f]
  ARec fs _ -> maybe ANone id (lookup f fs)
  AUnion vs _ -> union (map (\x -> fieldOf cx x f) vs)
  _ -> ANone

-- ── Names and blocks ────────────────────────────────────────────

lookupName :: CapContext -> Env -> Text -> M AVal
lookupName cx env n = case Map.lookup n env of
  Just (SVal v) -> pure v
  Just (SLazy i e benv) -> fst <$> forceSlot cx i e benv
  Nothing -> global cx n

-- | A name from outside the program (the prelude, builtins), as a value
global :: CapContext -> Text -> M AVal
global cx n = do
  cached <- gets (Map.lookup n . stGlobals)
  case cached of
    Just v -> pure v
    Nothing -> case ccGlobal cx n of
      Nothing -> pure ANone
      Just ex -> do
        -- (recorded first, so that a definition that names itself ends)
        modify (\s -> s { stGlobals = Map.insert n ANone (stGlobals s) })
        (v, _) <- eval cx Map.empty ex
        let v' = case v of
              AClo c -> AClo c { cloId = "g:" <> n, cloName = Just n }
              _ -> v
        modify (\s -> s { stGlobals = Map.insert n v' (stGlobals s) })
        pure v'

-- | A block binding's value (and the effects of working it out), once
forceSlot :: CapContext -> Int -> Expr -> Env -> M (AVal, Effects)
forceSlot cx i e benv = do
  done <- gets (Map.lookup i . stSlots)
  busy <- gets (Set.member i . stSlotBusy)
  case done of
    Just r -> pure r
    Nothing | busy -> pure (ANone, Set.empty)
            | otherwise -> do
                modify (\s -> s { stSlotBusy = Set.insert i (stSlotBusy s) })
                r <- eval cx benv e
                modify (\s -> s { stSlots = Map.insert i r (stSlots s), stSlotBusy = Set.delete i (stSlotBusy s) })
                pure r

-- | A block's bindings (recursive), and the effects of its values. Its
-- declared functions are checked here, with nothing given to them.
evalBlock :: CapContext -> Env -> [Binding] -> M (Env, Effects)
evalBlock cx env bs = do
  let vbs = [ b | b <- bs, bindDomain b `elem` [Value, Lazy] ]
      decls = Map.fromList [ (bindName b, ccResolve cx (bindBody b)) | b <- bs, bindDomain b == Trait ]
  ids <- mapM (const fresh) vbs
  -- (the block's functions are known by their code and what the block
  -- captures from outside it)
  sites <- mapM (siteOf . bindBody) vbs
  names <- Set.unions <$> mapM (uncurry namesAt) (zip sites (map bindBody vbs))
  cap <- captured cx env names
  keys <- mapM (\site -> identity site cap) sites
  let env' = foldl (\m (i, k, b) -> Map.insert (bindName b) (slotFor i k b) m) env (zip3 ids keys vbs)
      slotFor i k b =
        let decl = Map.lookup (bindName b) decls
            named ps body = SVal (AClo (Clo k (Just (bindName b)) decl ps ps [] body env'))
        in case (bindParams b, bindBody b) of
             (ps@(_:_), body) -> named ps body
             ([], body@(Lam _ _)) -> let (ps, inner) = lams body in named ps inner
             _ -> SLazy i (bindBody b) env'
  efs <- forM (zip ids vbs) $ \(_, b) -> withPos (bindPos b) $ case Map.lookup (bindName b) env' of
    Just (SLazy i e benv) -> snd <$> forceSlot cx i e benv
    Just (SVal (AClo c)) | isJust (cloDecl c) -> do
      -- (a parameter named world is taken to be given world)
      _ <- apply cx (AClo c) [ if lamParamName p == "world" then ACap [] else ANone | p <- cloRemaining c ]
      pure Set.empty
    _ -> pure Set.empty
  pure (env', Set.unions efs)

lams :: Expr -> ([Text], Expr)
lams (Lam p b) = let (ps, inner) = lams b in (p : ps, inner)
lams e = ([], e)

-- ── Evaluation ──────────────────────────────────────────────────

eval :: CapContext -> Env -> Expr -> M (AVal, Effects)
eval cx env expr = case expr of
  Name n -> (\v -> (v, Set.empty)) <$> lookupName cx env n
  FieldAccess x f -> do
    (v, e) <- eval cx env x
    pure (fieldOf cx v f, e)
  App _ _ -> do
    let (fn, args) = spine expr []
    (vf, e0) <- eval cx env fn
    avs <- mapM (eval cx env) args
    (r, e1) <- apply cx vf (map fst avs)
    pure (r, Set.unions (e0 : e1 : map snd avs))
  BinOp "|>" l r -> eval cx env (App r l)
  BinOp "<|" l r -> eval cx env (App l r)
  BinOp op l r -> do
    (vl, el) <- eval cx env l
    (vr, er) <- eval cx env r
    -- (an operator the program defines is a call of it)
    case Map.lookup op env of
      Just _ -> do
        vop <- lookupName cx env op
        (v, e) <- apply cx vop [vl, vr]
        pure (v, Set.unions [el, er, e])
      Nothing -> pure (union [vl, vr], Set.union el er)
  Lam _ _ -> do
    let (ps, body) = lams expr
    c <- mkClo cx env Nothing ps body
    pure (AClo c, Set.empty)
  Record _ bs -> do
    fs <- forM [ b | b <- bs, bindDomain b `elem` [Value, Lazy] ] $ \b ->
      if null (bindParams b)
        then do (v, e) <- eval cx env (bindBody b); pure ((bindName b, v), e)
        else do
          c <- mkClo cx env (Just (bindName b)) (bindParams b) (bindBody b)
          pure ((bindName b, AClo c), Set.empty)
    pure (record (map fst fs), Set.unions (map snd fs))
  Namespace bs -> do
    (env', e) <- evalBlock cx env bs
    fs <- forM [ bindName b | b <- bs, bindDomain b `elem` [Value, Lazy] ] $ \n -> do
      v <- lookupName cx env' n
      pure (n, v)
    pure (record fs, e)
  With body bs -> do
    (env', e) <- evalBlock cx env bs
    (v, e2) <- eval cx env' body
    pure (v, Set.union e e2)
  Case sc alts -> do
    (vs, es) <- eval cx env sc
    rs <- forM alts $ \(Alt p g b) -> do
      env' <- bindPat cx env p vs
      eg <- maybe (pure Set.empty) (fmap snd . eval cx env') g
      (vb, eb) <- eval cx env' b
      pure (vb, Set.union eg eb)
    pure (union (map fst rs), Set.unions (es : map snd rs))
  Thunk x -> eval cx env x
  Quote x -> eval cx env x
  Splice x -> eval cx env x
  ListLit es -> do
    vs <- mapM (eval cx env) es
    let lst = foldr (\v t -> record [("head", v), ("tail", t)]) ANone (map fst vs)
    pure (lst, Set.unions (map snd vs))
  _ -> pure (ANone, Set.empty)

spine :: Expr -> [Expr] -> (Expr, [Expr])
spine (App f x) acc = spine f (x : acc)
spine e acc = (e, acc)

-- | A pattern's names, bound to what they match in a value
bindPat :: CapContext -> Env -> Pat -> AVal -> M Env
bindPat cx env p v = case p of
  PVar x -> pure (Map.insert x (SVal v) env)
  PRec _ fs -> foldM (\m (f, q) -> bindPat cx m q (fieldOf cx v f)) env fs
  PList ps rest -> do
    let el = elems (8 :: Int) v
    env' <- foldM (\m q -> bindPat cx m q el) env ps
    pure (maybe env' (\r -> Map.insert r (SVal v) env') rest)
  _ -> pure env
  where
    elems 0 _ = ANone
    elems d (ARec fs _) = union [maybe ANone id (lookup "head" fs), maybe ANone (elems (d - 1)) (lookup "tail" fs)]
    elems d (AUnion vs _) = union (map (elems d) vs)
    elems _ _ = ANone

-- ── Calls ───────────────────────────────────────────────────────

apply :: CapContext -> AVal -> [AVal] -> M (AVal, Effects)
apply _ v [] = pure (v, Set.empty)
apply cx v args = case v of
  AClo c -> applyClo cx c args
  ACap p -> do
    -- (a capability called: its effect; what it is given may run there,
    -- as task.spawn's function does)
    e <- Set.unions <$> mapM (escape cx) args
    pure (ANone, Set.union e (maybe (under cx p) id (Map.lookup p (leaves cx))))
  AUnion vs _ -> do
    rs <- mapM (\x -> apply cx x args) vs
    pure (union (map fst rs), Set.unions (map snd rs))
  _ -> do
    e <- Set.unions <$> mapM (escape cx) args
    pure (ANone, e)

applyClo :: CapContext -> Clo -> [AVal] -> M (AVal, Effects)
applyClo cx c args = do
  let ps = cloRemaining c
      n = min (length ps) (length args)
      (now, rest) = splitAt n args
      env' = foldl (\m (p, a) -> Map.insert (lamParamName p) (SVal a) m) (cloEnv c) (zip ps now)
      c' = c { cloEnv = env', cloRemaining = drop n ps, cloSigs = cloSigs c ++ map sig now }
  if not (null (cloRemaining c'))
    then pure (AClo c', Set.empty)
    else do
      (r, e) <- analyse cx c'
      (r2, e2) <- apply cx r rest
      pure (r2, Set.union e e2)

-- | A function's body, with everything it takes given: memoised by what it
-- was given; a call of one already being analysed adds nothing new
analyse :: CapContext -> Clo -> M (AVal, Effects)
analyse cx c = do
  let key = (cloId c, cloSigs c)
  memo <- gets (Map.lookup key . stMemo)
  busy <- gets (Set.member key . stBusy)
  depth <- gets stDepth
  case memo of
    Just r -> pure r
    Nothing
      | busy -> pure (ANone, Set.empty)
      | depth >= maxDepth -> do
          -- (too deep to follow: what it was given may do anything)
          e <- Set.unions <$> mapM (\p -> lookupName cx (cloEnv c) (lamParamName p) >>= escape cx) (cloParams c)
          pure (ANone, e)
      | otherwise -> do
          callPos <- gets stPos
          oldName <- gets stName
          modify (\s -> s { stBusy = Set.insert key (stBusy s), stDepth = depth + 1
                          , stName = maybe (stName s) id (cloName c) })
          (r, e) <- eval cx (cloEnv c) (cloBody c)
          modify (\s -> s { stBusy = Set.delete key (stBusy s), stDepth = depth
                          , stMemo = Map.insert key (r, e) (stMemo s), stPos = callPos, stName = oldName })
          case (cloName c, cloDecl c) of
            (Just n, Just d) | not (e `Set.isSubsetOf` d) ->
              modify (\s -> s { stIssues = CapIssue callPos n
                                  ("effect violation: " <> n <> " declared :~ " <> fmt d
                                   <> " but uses " <> fmt (Set.difference e d)) : stIssues s })
            _ -> pure ()
          pure (r, e)
  where
    fmt es | Set.null es = "[]"
           | otherwise = "[" <> T.intercalate ", " (Set.toList es) <> "]"

-- | What a value can do once out of sight: a capability all it holds, a
-- function what it does when called
escape :: CapContext -> AVal -> M Effects
escape cx v = case v of
  ACap p -> pure (under cx p)
  ARec fs d -> once d (Set.unions <$> mapM (escape cx . snd) fs)
  AUnion vs d -> once d (Set.unions <$> mapM (escape cx) vs)
  AClo c -> do
    (r, e) <- apply cx (AClo c) (map (const ANone) (cloRemaining c))
    e2 <- case r of
      AClo _ -> pure Set.empty   -- (a function returning one: followed no further)
      _ -> escape cx r
    pure (Set.union e e2)
  ANone -> pure Set.empty
  where
    -- (records share parts: each is followed once)
    once :: Text -> M Effects -> M Effects
    once d act = do
      done <- gets (Map.lookup d . stEscaped)
      case done of
        Just e -> pure e
        Nothing -> do
          modify (\st -> st { stEscaped = Map.insert d Set.empty (stEscaped st) })
          e <- act
          modify (\st -> st { stEscaped = Map.insert d e (stEscaped st) })
          pure e
