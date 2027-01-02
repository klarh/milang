{-# LANGUAGE OverloadedStrings #-}
-- | Stream fusion and other AST-to-AST optimizations.
-- Runs after reduction, before codegen.
module Core.Optimize (optimize) where

import Core.Syntax
import Core.Reduce (substExpr, exprFreeVars, exprSize)
import qualified Data.Text as T
import qualified Data.Set as Set
import Data.List (nub, foldl')
import qualified Data.Map.Strict as Map

-- | Apply all optimization passes to the top-level expression.
optimize :: Expr -> Expr
optimize = wrapTailRecBindings
         . everywhere lastStmtResult
         . everywherePrelude specializeKnownCalls
         . everywhere betaReduce
         . specializeStaticFns
         . everywherePrelude fuseFoldMap

-- | A block whose result is its last statement (`{ ...; _stmt = e; _stmt }`,
-- as a function body of statements reduces to) has e as its result: the
-- same order of evaluation, and a call in e is then in tail position (a
-- loop of statements that calls itself last no longer grows the stack).
lastStmtResult :: Expr -> Expr
lastStmtResult (With (Name x) bs)
  | not (null bs)
  , b <- last bs
  , bindName b == x, bindDomain b == Value, null (bindParams b)
  , length [() | b' <- bs, bindName b' == x] == 1
  , not (any (Set.member x . exprFreeVars . bindBody) bs)
  = if null (init bs) then bindBody b else With (bindBody b) (init bs)
lastStmtResult e = e

-- | Names the fusion and specialization rules recognise as the prelude's
-- (fold, map, filter, range).
ruleNames :: Set.Set T.Text
ruleNames = Set.fromList ["fold", "map", "filter", "range", "_range_acc", "_foldRange"]

-- | Like everywhere, but f is only applied where none of ruleNames is bound
-- to anything other than the prelude's definition (a block binding that is
-- the prelude alias, `fold = _S123_fold`). A module defining its own fold,
-- or a lambda parameter named map, must not get the prelude's rewrites.
everywherePrelude :: (Expr -> Expr) -> Expr -> Expr
everywherePrelude f = goS Set.empty
  where
    goS sh e = (if Set.null sh then f else id) (go sh e)
    go sh (BinOp op l r)      = BinOp op (goS sh l) (goS sh r)
    go sh (App fn arg)        = App (goS sh fn) (goS sh arg)
    go sh (Lam p body)        = Lam p (goS (shadow sh [p]) body)
    go sh (Record tag bs)     = Record tag (map (goB sh) bs)
    go sh (FieldAccess e fld) = FieldAccess (goS sh e) fld
    go sh (Namespace bs)      = let sh' = bindScope sh bs in Namespace (map (goB sh') bs)
    go sh (Case scrut alts)   = Case (goS sh scrut) (map (goA sh) alts)
    go sh (Thunk body)        = Thunk (goS sh body)
    go sh (ListLit es)        = ListLit (map (goS sh) es)
    go sh (With body bs)      = let sh' = bindScope sh bs in With (goS sh' body) (map (goB sh') bs)
    go sh (Quote e)           = Quote (goS sh e)
    go sh (Splice e)          = Splice (goS sh e)
    go _ e                    = e
    goB sh b = b { bindBody = goS sh (bindBody b) }
    goA sh (Alt pat guard body) =
      let sh' = shadow sh (Set.toList (patBound pat))
      in Alt pat (fmap (goS sh') guard) (goS sh' body)
    shadow sh ns = Set.union sh (Set.intersection ruleNames (Set.fromList ns))
    bindScope sh bs = foldl scopeOf sh [b | b <- bs, bindDomain b `elem` [Value, Lazy]]
    scopeOf sh b
      | not (bindName b `Set.member` ruleNames) = sh
      | isPreludeAlias (bindName b) (bindBody b) = Set.delete (bindName b) sh
      | otherwise = Set.insert (bindName b) sh
    isPreludeAlias n (Name m) = m /= n && stripShadowPrefix m == n
    isPreludeAlias _ _ = False
    patBound PWild = Set.empty
    patBound (PVar v) = Set.singleton v
    patBound (PLit _) = Set.empty
    patBound (PRec _ fs) = Set.unions [patBound q | (_, q) <- fs]
    patBound (PList ps mr) = Set.unions (map patBound ps) `Set.union` maybe Set.empty Set.singleton mr

-- | Apply a transformation to every sub-expression (bottom-up).
everywhere :: (Expr -> Expr) -> Expr -> Expr
everywhere f = f . go
  where
    go (BinOp op l r)     = BinOp op (everywhere f l) (everywhere f r)
    go (App fn arg)       = App (everywhere f fn) (everywhere f arg)
    go (Lam p body)       = Lam p (everywhere f body)
    go (Record tag bs)    = Record tag (map goB bs)
    go (FieldAccess e fld) = FieldAccess (everywhere f e) fld
    go (Namespace bs)     = Namespace (map goB bs)
    go (Case scrut alts)  = Case (everywhere f scrut) (map goA alts)
    go (Thunk body)       = Thunk (everywhere f body)
    go (ListLit es)       = ListLit (map (everywhere f) es)
    go (With body bs)     = With (everywhere f body) (map goB bs)
    go (Quote e)          = Quote (everywhere f e)
    go (Splice e)         = Splice (everywhere f e)
    go e                  = e  -- IntLit, FloatLit, SizedInt, SizedFloat, StringLit, Name, Import, CFunction, Error

    goB b = b { bindBody = everywhere f (bindBody b) }
    goA (Alt pat guard body) = Alt pat (fmap (everywhere f) guard) (everywhere f body)

-- | Stream fusion rewrites:
--   fold f acc (map g xs)    → fold (\a x -> f a (g x)) acc xs
--   fold f acc (filter p xs) → fold (\a x -> if (p x) (f a x) a) acc xs
--   fold f acc (range s e)   → _foldRange f acc s e
fuseFoldMap :: Expr -> Expr
fuseFoldMap
  -- fold f acc (map g xs) → fold (\a x -> f a (g x)) acc xs
  (App (App (App (Name "fold") f) acc)
       (App (App (Name "map") g) xs))
  = fuseFoldMap $
    App (App (App (Name "fold") (fusedMapBody f g)) acc) xs

fuseFoldMap
  -- fold f acc (filter p xs) → fold (\a x -> if (p x) (f a x) a) acc xs
  (App (App (App (Name "fold") f) acc)
       (App (App (Name "filter") p) xs))
  = fuseFoldMap $
    App (App (App (Name "fold") (fusedFilterBody f p)) acc) xs

fuseFoldMap
  -- fold f acc (range start end) → _foldRange f acc start end
  -- After reduction, range is expanded to _range_acc start end Nil
  (App (App (App (Name "fold") f) acc)
       (App (App (App (Name "_range_acc") start) end) (Record "Nil" [])))
  = App (App (App (App (Name "_foldRange") f) acc) start) end

fuseFoldMap
  -- Also match unexpanded form in case range survives reduction
  (App (App (App (Name "fold") f) acc)
       (App (App (Name "range") start) end))
  = App (App (App (App (Name "_foldRange") f) acc) start) end

fuseFoldMap e = e

-- | Defunctionalization: when fold/_foldRange/map/filter are called with a
-- known lambda, create a specialized version that inlines the lambda body.
-- This eliminates mi_apply dispatch overhead (2 calls + 1 alloc per iteration).
-- The specialized functions are self-recursive, so wrapTailRecBindings
-- will automatically add TCO (goto loops).
specializeKnownCalls :: Expr -> Expr

-- fold (\a x -> body) init xs →
--   let _sfoldN lst acc = case lst of
--         Nil → acc
--         Cons{head=h, tail=t} → _sfoldN t body[a:=acc, x:=h]
--         Nothing → acc
--         Just{val=v} → body[a:=acc, x:=v]
--         _ → fold (\a x -> body) acc _   (wildcard fallback)
--   in _sfoldN xs init
specializeKnownCalls
  (App (App (App (Name "fold") (Lam a0 (Lam x0 body0))) initE) xs)
  = With (App (App (Name specName) xs) initE) (stepBindings ++ [specBinding])
  where
    -- A large step body is not copied into each branch (Cons, Just and the
    -- fallback's lambda): it becomes one known function the branches call
    -- directly, which the backend compiles to a plain C call.
    bigBody = exprSize body0 > 30
    stepName = specName <> "_step"
    (a, x, body)
      | bigBody = (stepName <> "_pa", stepName <> "_px",
                   App (App (Name stepName) (Name (stepName <> "_pa"))) (Name (stepName <> "_px")))
      | otherwise = (a0, x0, body0)
    stepBindings
      | bigBody = [Binding { bindName = stepName, bindParams = []
                           , bindBody = Lam a0 (Lam x0 body0)
                           , bindDomain = Value, bindPos = Nothing }]
      | otherwise = []
    specName = freshPrefix "_sfold" (body0, initE, xs)
    aP = specName <> "_a"
    lstP = specName <> "_l"
    hP = specName <> "_h"
    tP = specName <> "_t"
    body' = subst a (Name aP) (subst x (Name hP) body)
    -- fold is polymorphic: handles List (Nil/Cons) AND Maybe (Nothing/Just).
    -- Wildcard fallback delegates to the original fold for any other ADT.
    valP = specName <> "_v"
    fallbackP = specName <> "_f"
    bodyJust = subst a (Name aP) (subst x (Name valP) body)
    origLam = if bigBody then Name stepName else Lam a (Lam x body)
    fallback = App (App (App (Name "fold") origLam) (Name aP)) (Name fallbackP)
    specBinding = Binding
      { bindName = specName
      , bindParams = []
      -- The list comes first so that a recursive call reads the cell's tail
      -- before running the step: the step can trigger a GC, and the
      -- matched cell is not a GC root.
      , bindBody = Lam lstP (Lam aP
          (Case (Name lstP)
            [ Alt (PRec "Nil" []) Nothing (Name aP)
            , Alt (PRec "Cons" [("head", PVar hP), ("tail", PVar tP)]) Nothing
                (App (App (Name specName) (Name tP)) body')
            , Alt (PRec "Nothing" []) Nothing (Name aP)
            , Alt (PRec "Just" [("val", PVar valP)]) Nothing bodyJust
            , Alt (PVar fallbackP) Nothing fallback
            ]))
      , bindDomain = Value
      , bindPos = Nothing
      }

-- _foldRange (\a x -> body) init start end →
--   let _sfrN acc i end' = if (i >= end') acc (_sfrN body[a:=acc, x:=i] (i+1) end')
--   in _sfrN init start end
specializeKnownCalls
  (App (App (App (App (Name "_foldRange") (Lam a (Lam x body))) initE) startE) endE)
  = With (App (App (App (Name specName) initE) startE) endE) [specBinding]
  where
    specName = freshPrefix "_sfr" (body, initE, startE)
    aP = specName <> "_a"
    iP = specName <> "_i"
    eP = specName <> "_e"
    body' = subst a (Name aP) (subst x (Name iP) body)
    specBinding = Binding
      { bindName = specName
      , bindParams = []
      , bindBody = Lam aP (Lam iP (Lam eP
          (ifExpr (BinOp ">=" (Name iP) (Name eP))
                  (Name aP)
                  (App (App (App (Name specName) body')
                            (BinOp "+" (Name iP) (IntLit 1)))
                       (Name eP)))))
      , bindDomain = Value
      , bindPos = Nothing
      }

-- map (\x -> body) xs — not specialized because:
-- 1. map is usually fused into fold by fuseFoldMap (fold f acc (map g xs))
-- 2. Standalone recursive map is not tail-recursive, would blow stack on large lists
-- 3. Same for filter
-- These are handled by fusion into fold, which IS specialized above.

specializeKnownCalls e = e

-- | Specialization on a function argument: a top-level function calling
-- itself with one of its parameters passed on unchanged (sumRange f lo hi
-- acc = ... sumRange f (lo + 1) hi (acc + f lo)), called with a lambda
-- there that uses only top-level names, gets a copy with the lambda in
-- place of the parameter, and the call calls the copy. betaReduce then
-- applies the lambda where the copy called the parameter: the loop no
-- longer calls a closure (and, on numbers, the code generator can make it
-- a worker). At most eight copies of a function, of at most 400 nodes
-- each; a function whose name is bound anywhere else is left alone.
specializeStaticFns :: Expr -> Expr
specializeStaticFns (Namespace bs0) =
  let binders = allBinders (Namespace bs0)
      tops = Set.fromList [ bindName b | b <- bs0 ]
      -- (function name -> parameters, body, positions passed on unchanged)
      cands = Map.fromList
        [ (bindName b, (ps, body, st))
        | b <- bs0, bindDomain b == Value
        , let (ps, body) = lamsOf (foldr Lam (bindBody b) (bindParams b))
        , length ps >= 2, exprSize body <= 400
        , Map.findWithDefault (0 :: Int) (bindName b) binders == 1
        , Set.member (bindName b) (exprFreeVars body)
        , let st = staticPositions (bindName b) ps body
        , not (null st) ]
      -- the calls to specialize: (function, position, lambda); the
      -- lambda's names are top-level ones bound nowhere else (not a local
      -- of the same name where it is written, nor one inside the function)
      onlyTop n = Set.member n tops && Map.findWithDefault (0 :: Int) n binders == 1
      keyOf e = case spine e of
        (Name f, args) | Just (ps, body, st) <- Map.lookup f cands, length args >= length ps ->
          [ (f, i, a) | i <- st, let a = args !! i, isClosedLam onlyTop a
                      , Set.null (Set.intersection (exprFreeVars a) (Map.keysSet (allBinders body))) ]
        _ -> []
      found = nub (collectAll keyOf (Namespace bs0))
      perFn = Map.fromListWith (++) [ (f, [k]) | k@(f, _, _) <- found ]
      chosen = concat [ take 8 ks | ks <- Map.elems perFn ]
      -- (_S0_: a top-level name the optimizer adds, see Main's optimizerNames)
      names = [ (k, "_S0_" <> f <> "__spec" <> T.pack (show n))
              | (n, k@(f, _, _)) <- zip [(1 :: Int) ..] chosen ]
      -- a copy: the parameter gone, the lambda in its place, its calls of
      -- itself calling the copy without that argument
      copyOf (k@(f, i, lam), nm) =
        let (ps, body, _) = cands Map.! f
            p = ps !! i
            ps' = [ q | (j, q) <- zip [0 ..] ps, j /= i ]
            body' = subst p lam (dropArg f i (length ps) nm body)
        in Binding { bindName = nm, bindParams = [], bindBody = foldr Lam body' ps'
                   , bindDomain = Value, bindPos = Nothing } <$ Just k
      copies = [ b | Just b <- map copyOf names ]
      rewrite e = case spine e of
        (Name f, args) | Just (ps, _, st) <- Map.lookup f cands, length args >= length ps
                       , (i, nm) : _ <- [ (i, nm) | i <- st, Just nm <- [lookup (f, i, args !! i) names] ] ->
          foldl App (Name nm) [ a | (j, a) <- zip [0 ..] args, j /= i ]
        _ -> e
  in if null names then Namespace bs0
     -- (the copies first: functions, defined before any value that calls
     -- one is computed)
     else Namespace (copies ++ map (\b -> b { bindBody = everywhere rewrite (bindBody b) }) bs0)
specializeStaticFns e = e

-- | A function's parameters (its lambdas) and body
lamsOf :: Expr -> ([T.Text], Expr)
lamsOf (Lam p b) | not (isQuotedParam p) = let (ps, body) = lamsOf b in (p : ps, body)
lamsOf e = ([], e)

spine :: Expr -> (Expr, [Expr])
spine = go []
  where go acc (App f x) = go (x : acc) f
        go acc f = (f, acc)

-- | The positions of f's parameters that every use of f in its body passes
-- on unchanged (f only ever called with all its arguments; the parameter
-- never bound again inside)
staticPositions :: T.Text -> [T.Text] -> Expr -> [Int]
staticPositions f ps body =
  let n = length ps
      inner = allBinders body
      uses = collectAll (\e -> case spine e of
                           (Name g, args@(_ : _)) | g == f -> [args]
                           _ -> []) body
      -- (every occurrence of f is the head of one of these calls)
      occurrences = countName f body
      saturated = all (\as -> length as >= n) uses && length uses == occurrences
  in if not saturated then []
     else [ i | (i, p) <- zip [0 ..] ps, Map.notMember p inner
              , all (\as -> as !! i == Name p) uses ]

-- | How many times each name is bound (bindings, lambdas, patterns)
allBinders :: Expr -> Map.Map T.Text Int
allBinders = foldl' (\m n -> Map.insertWith (+) n 1 m) Map.empty . go
  where
    go e = case e of
      Lam p b -> lamParamName p : go b
      With b bs -> concatMap goB bs ++ go b
      Namespace bs -> concatMap goB bs
      Record _ bs -> concatMap (go . bindBody) bs
      Case sc alts -> go sc ++ concat [ patVars pat ++ maybe [] go g ++ go b | Alt pat g b <- alts ]
      _ -> concatMap go (exprChildren e)
    goB b = bindName b : bindParams b ++ go (bindBody b)
    patVars p = case p of
      PVar v -> [v]
      PRec _ fs -> concatMap (patVars . snd) fs
      PList qs r -> concatMap patVars qs ++ maybe [] pure r
      _ -> []

-- | Occurrences of a name
countName :: T.Text -> Expr -> Int
countName n e = case e of
  Name m -> if m == n then 1 else 0
  _ -> sum (map (countName n) (exprChildren e))

-- | What f finds in every sub-expression, outermost first; a call is seen
-- whole (its head and all its arguments), not also as the partial
-- applications it is made of
collectAll :: (Expr -> [a]) -> Expr -> [a]
collectAll f e = f e ++ concatMap (collectAll f) (subExprs e)
  where
    subExprs x = case x of
      App _ _ -> let (hd, args) = spine x in hd : args
      _ -> exprChildren x

-- | A lambda using no names but top-level ones (and its own)
isClosedLam :: (T.Text -> Bool) -> Expr -> Bool
isClosedLam onlyTop e = case e of
  Lam _ _ -> all onlyTop (Set.toList (exprFreeVars e)) && exprSize e <= 200
  _ -> False

-- | f's calls of itself (with n arguments or more) as calls of nm without
-- argument i
dropArg :: T.Text -> Int -> Int -> T.Text -> Expr -> Expr
dropArg f i n nm = everywhere go
  where
    go e = case spine e of
      (Name g, args) | g == f, length args >= n -> foldl App (Name nm) [ a | (j, a) <- zip [0 ..] args, j /= i ]
      _ -> e

-- | Generate a unique specialization name by scanning sub-expressions for
-- existing names with the same prefix. Prevents name collisions when
-- the same optimization fires on nested expressions (e.g., fold inside fold).
freshPrefix :: T.Text -> (Expr, Expr, Expr) -> T.Text
freshPrefix base (e1, e2, e3) =
  let existing = Set.unions [collectNames e1, collectNames e2, collectNames e3]
      candidates = base : [base <> T.pack (show i) | i <- [(2::Int)..]]
  in head [c | c <- candidates, c `Set.notMember` existing]

-- | Collect all names (variable references and binding names) in an expression.
collectNames :: Expr -> Set.Set T.Text
collectNames = go
  where
    go (Name n)          = Set.singleton n
    go (App f x)         = Set.union (go f) (go x)
    go (Lam p body)      = Set.insert p (go body)
    go (BinOp _ l r)     = Set.union (go l) (go r)
    go (Case scrut alts) = Set.union (go scrut)
                             (Set.unions [Set.union (maybe Set.empty go g) (go b)
                                         | Alt _ g b <- alts])
    go (With body bs)    = Set.union (go body) (Set.unions (map goB bs))
    go (Record _ bs)     = Set.unions (map goB bs)
    go (FieldAccess e _) = go e
    go (Thunk body)      = go body
    go (ListLit es)      = Set.unions (map go es)
    go (Quote e)         = go e
    go (Splice e)        = go e
    go (Namespace bs)    = Set.unions (map goB bs)
    go _                 = Set.empty
    goB b = Set.insert (bindName b) (go (bindBody b))

-- | Beta-reduce: App (Lam x body) arg → body[x := arg]
betaReduce :: Expr -> Expr
betaReduce (App (Lam x body) arg) = betaReduce (subst x arg body)
betaReduce e = e

-- | Capture-avoiding substitution: replace all free occurrences of a variable
-- with an expression, alpha-renaming binders as needed to avoid capture.
subst :: T.Text -> Expr -> Expr -> Expr
subst x r = go
  where
    rFVs = exprFreeVars r
    go (Name n) | n == x = r
    go e@(Name _) = e
    go (App fn arg) = App (go fn) (go arg)
    go e@(Lam p _) | p == x = e  -- shadowed
    go (Lam p body)
      | p `Set.member` rFVs =
          -- p would capture a free var in r — alpha-rename p
          let p' = freshName p (Set.union rFVs (collectNames body))
          in Lam p' (go (substSimple p (Name p') body))
      | otherwise = Lam p (go body)
    go (BinOp op l r2) = BinOp op (go l) (go r2)
    go (Case scrut alts) = Case (go scrut) (map goA alts)
      where goA (Alt pat guard body)
              | bindsName x pat = Alt pat guard body  -- shadowed by pattern
              | otherwise =
                  let capVars = patVarNames pat `Set.intersection` rFVs
                  in if Set.null capVars
                     then Alt pat (fmap go guard) (go body)
                     else -- rename captured pattern vars
                       let allNames = Set.unions [rFVs, collectNames body,
                                                  maybe Set.empty collectNames guard]
                           renames = [(v, freshName v allNames)
                                     | v <- Set.toList capVars]
                           pat' = foldr (\(old, new) p -> renamePat old new p) pat renames
                           renBody = foldr (\(old, new) b -> substSimple old (Name new) b) body renames
                           renGuard = fmap (\g -> foldr (\(old, new) b -> substSimple old (Name new) b) g renames) guard
                       in Alt pat' (fmap go renGuard) (go renBody)
    go (With body bs) = With (go body) (map goB bs)
      where goB b | bindName b == x = b  -- shadowed
                  | otherwise = b { bindBody = go (bindBody b) }
    go (Record tag bs) = Record tag (map (\b -> b { bindBody = go (bindBody b) }) bs)
    go (FieldAccess e fld) = FieldAccess (go e) fld
    go (Thunk body) = Thunk (go body)
    go (ListLit es) = ListLit (map go es)
    go (Quote e) = Quote (go e)
    go (Splice e) = Splice (go e)
    go e = e  -- IntLit, FloatLit, StringLit, etc.

-- | Simple substitution (no capture avoidance needed — for renaming only).
substSimple :: T.Text -> Expr -> Expr -> Expr
substSimple v rep (Name n) | n == v = rep
substSimple _ _ e@(Name _) = e
substSimple v rep (App fn arg) = App (substSimple v rep fn) (substSimple v rep arg)
substSimple v _ e@(Lam p _) | p == v = e
substSimple v rep (Lam p body) = Lam p (substSimple v rep body)
substSimple v rep (BinOp op l r) = BinOp op (substSimple v rep l) (substSimple v rep r)
substSimple v rep (Case scrut alts) = Case (substSimple v rep scrut) (map goA alts)
  where goA (Alt pat guard body)
          | bindsName v pat = Alt pat guard body
          | otherwise = Alt pat (fmap (substSimple v rep) guard) (substSimple v rep body)
substSimple v rep (With body bs) = With (substSimple v rep body) (map goB bs)
  where goB b | bindName b == v = b
              | otherwise = b { bindBody = substSimple v rep (bindBody b) }
substSimple v rep (Record tag bs) = Record tag (map (\b -> b { bindBody = substSimple v rep (bindBody b) }) bs)
substSimple v rep (FieldAccess e fld) = FieldAccess (substSimple v rep e) fld
substSimple v rep (Thunk body) = Thunk (substSimple v rep body)
substSimple v rep (ListLit es) = ListLit (map (substSimple v rep) es)
substSimple v rep (Quote e) = Quote (substSimple v rep e)
substSimple v rep (Splice e) = Splice (substSimple v rep e)
substSimple _ _ e = e

-- | Generate a fresh variable name by appending primes until unique.
freshName :: T.Text -> Set.Set T.Text -> T.Text
freshName base existing = head [n | n <- candidates, not (n `Set.member` existing)]
  where candidates = [base <> T.replicate i "'" | i <- [1..]]

-- | Get all variable names bound in a pattern.
patVarNames :: Pat -> Set.Set T.Text
patVarNames (PVar v) = Set.singleton v
patVarNames (PRec _ ps) = Set.unions [patVarNames p | (_, p) <- ps]
patVarNames (PList ps mr) = Set.unions (map patVarNames ps) <>
                            maybe Set.empty Set.singleton mr
patVarNames _ = Set.empty

-- | Rename a variable in a pattern.
renamePat :: T.Text -> T.Text -> Pat -> Pat
renamePat old new (PVar v) | v == old = PVar new
renamePat old new (PRec tag ps) = PRec tag [(f, renamePat old new p) | (f, p) <- ps]
renamePat old new (PList ps mr) = PList (map (renamePat old new) ps)
                                        (fmap (\v -> if v == old then new else v) mr)
renamePat _ _ p = p

-- | Check if a pattern binds a given variable name.
bindsName :: T.Text -> Pat -> Bool
bindsName n (PVar v) = n == v
bindsName n (PRec _ bs) = any (\(_, p) -> bindsName n p) bs
bindsName n (PList ps mr) = any (bindsName n) ps || maybe False (== n) mr
bindsName _ _ = False

-- | Build: \a x -> f a (g x)
fusedMapBody :: Expr -> Expr -> Expr
fusedMapBody f g =
  Lam "_fa" (Lam "_fx" (App (App f (Name "_fa")) (App g (Name "_fx"))))

-- | Build: \a x -> if (p x) (f a x) a
-- The if is encoded as the double-case truthiness pattern that the reducer produces.
fusedFilterBody :: Expr -> Expr -> Expr
fusedFilterBody f p =
  Lam "_fa" (Lam "_fx"
    (ifExpr (App p (Name "_fx"))
            (App (App f (Name "_fa")) (Name "_fx"))
            (Name "_fa")))

-- | Build the canonical if-then-else double-case pattern.
-- This matches what the reducer produces for `if cond then else`,
-- and will be detected by the EXPR_IF optimization in codegen.
ifExpr :: Expr -> Expr -> Expr -> Expr
ifExpr cond thenBr elseBr =
  Case (truthinessCheck cond)
    [ Alt (PLit (IntLit 0)) Nothing elseBr
    , Alt PWild Nothing thenBr
    ]

truthinessCheck :: Expr -> Expr
truthinessCheck cond = Case cond
  [ Alt (PRec "False" [])          Nothing (IntLit 0)
  , Alt (PRec "Nil" [])            Nothing (IntLit 0)
  , Alt (PRec "Nothing" [])        Nothing (IntLit 0)
  , Alt (PLit (IntLit 0))          Nothing (IntLit 0)
  , Alt (PLit (StringLit ""))      Nothing (IntLit 0)
  , Alt PWild                      Nothing (IntLit 1)
  ]

-- | Transform top-level self-recursive functions into With-wrapped form
-- so that matchTailLoop in codegen can detect them.
--
-- A binding like:
--   collatz = Lam n (Lam acc body)     -- body contains App(App(Name "collatz") ...) in tail position
--
-- Becomes:
--   collatz = Lam n (Lam acc (With (App(App(Name "_collatz_loop") (Name "n")) (Name "acc"))
--                                  [Binding "_collatz_loop" (Lam n (Lam acc body'))]))
--
-- where body' has "collatz" references replaced with "_collatz_loop".
wrapTailRecBindings :: Expr -> Expr
wrapTailRecBindings = go
  where
    go (Namespace bs) = Namespace (wrapBindingGroup bs)
    go (With body bs) = callLoopHere (go body) (wrapBindingGroup bs)
    go (Lam p body) = Lam p (go body)
    go (App f x) = App (go f) (go x)
    go (Case scrut alts) = Case (go scrut) (map goAlt alts)
    go (BinOp op l r) = BinOp op (go l) (go r)
    go (Record tag bs) = Record tag (map goB bs)
    go (FieldAccess e f) = FieldAccess (go e) f
    go (Thunk e) = Thunk (go e)
    go (ListLit es) = ListLit (map go es)
    go (Quote e) = Quote (go e)
    go (Splice e) = Splice (go e)
    go e = e

    goAlt (Alt pat guard body) = Alt pat (fmap go guard) (go body)
    goB b = b { bindBody = go (bindBody b) }

    -- A block giving a call, with all its arguments, of a local loop of its
    -- own that nothing else in it names (mandel's go, of cx and cy bound
    -- beside it): the loop is started there, in a block of its own, as
    -- codegen's matchNativeTailLoop finds it (a loop in the C, a worker
    -- over unboxed numbers), not made a closure of cx and cy first and
    -- called.
    callLoopHere body bs
      | (Name f, args@(_ : _)) <- spine body []
      , [b] <- filter ((== f) . bindName) bs
      , bindDomain b == Value, null (bindParams b)
      , (params, With loopCall [loopB]) <- unwrapLams' (bindBody b)
      , length params == length args
      , Just callArgs <- spineArgs (bindName loopB) loopCall
      , callArgs == map (Name . bindName) params
      , let others = filter ((/= f) . bindName) bs
      , not (any (Set.member f . exprFreeVars . bindBody) others)
      , not (any (Set.member f . exprFreeVars) args)
      -- (the loop's parameters start as the arguments: none of them named
      -- in an argument, nor the loop)
      , let argFVs = Set.unions (map exprFreeVars args)
      , not (any ((`Set.member` argFVs) . bindName) (loopB : params)) =
          let started = With (foldl App (Name (bindName loopB)) args) [loopB]
          in if null others then started else With started others
      | otherwise = With body bs
    spine (App g x) acc = spine g (x : acc)
    spine g acc = (g, acc)
    spineArgs n e = case spine e [] of
      (Name m, as) | m == n -> Just as
      _ -> Nothing

    -- Process a group of bindings: try mutual TCO, then individual self-TCO
    wrapBindingGroup bs =
      let mutualGroups = findMutualGroups bs
          -- Apply mutual wrapping, collecting which bindings were handled
          (mutualWrapped, handledNames) = applyMutualGroups mutualGroups bs
          -- Apply self-TCO to remaining bindings
      in map (\b -> if bindName b `elem` handledNames
                    then b  -- already handled by mutual TCO
                    else wrapAndRecurse b) mutualWrapped

    wrapAndRecurse b
      | bindDomain b == Value
      , let name = bindName b
      , not (T.null name)
      , let body = bindBody b
      , (params, innerBody) <- unwrapLams' body
      , not (null params)
      , isTailRecursive name innerBody
      , not (hasNonTailSelfCalls name innerBody) =
          let loopName = "_" <> name <> "_loop"
              renamedBody = renameSelfCalls name loopName innerBody
              callArgs = map (Name . bindName) params
              callExpr = foldl App (Name loopName) callArgs
              loopBinding = Binding
                { bindName = loopName
                , bindParams = []
                , bindBody = wrapLams params renamedBody
                , bindDomain = Value
                , bindPos = Nothing
                }
          in b { bindBody = wrapLams params (With callExpr [loopBinding]) }
      | otherwise = b { bindBody = go (bindBody b) }

-- | Unwrap lambda chain into (params as bindings, inner body)
unwrapLams' :: Expr -> ([Binding], Expr)
unwrapLams' (Lam p body) =
  let paramBinding = Binding { bindName = p, bindParams = [], bindBody = Name p, bindDomain = Value, bindPos = Nothing }
      (rest, inner) = unwrapLams' body
  in (paramBinding : rest, inner)
unwrapLams' e = ([], e)

-- | Re-wrap a body in lambdas from a list of param bindings
wrapLams :: [Binding] -> Expr -> Expr
wrapLams [] body = body
wrapLams (b:bs) body = Lam (bindName b) (wrapLams bs body)

-- | Check if an expression contains self-calls in tail position
isTailRecursive :: T.Text -> Expr -> Bool
isTailRecursive name = go
  where
    go (App fn _) = isSelfCall name fn || go fn
    go (Case _ alts) = any (\(Alt _ _ body) -> go body) alts
    go (With body _) = go body
    go _ = False

    isSelfCall n (Name n') = n == n'
    isSelfCall n (App fn _) = isSelfCall n fn
    isSelfCall _ _ = False

-- | Check if self-calls appear in non-tail positions
hasNonTailSelfCalls :: T.Text -> Expr -> Bool
hasNonTailSelfCalls name = not . allTailOnly name

-- | Returns True if all occurrences of `name` are in tail-call position
allTailOnly :: T.Text -> Expr -> Bool
allTailOnly name = tailGo
  where
    -- In tail position: self-call is OK, recurse into tail subexpressions
    tailGo (App fn arg)
      | isSelfApp fn = not (containsName name arg) && argsOk fn
      | otherwise = tailGo fn && not (containsName name arg)
    tailGo (Case scrut alts) =
      not (containsName name scrut) &&
      all (\(Alt _ g body) -> maybe True (not . containsName name) g && tailGo body) alts
    tailGo (With body bs) = tailGo body && all (\b -> not (containsName name (bindBody b))) (filter (\b -> bindName b /= name) bs)
    tailGo (BinOp _ l r) = not (containsName name l) && not (containsName name r)
    tailGo (Lam _ body) = not (containsName name body)
    tailGo (Name n) = n /= name
    tailGo (Quote e) = not (containsName name e)
    tailGo (Splice e) = not (containsName name e)
    tailGo (ListLit es) = all (not . containsName name) es
    tailGo (FieldAccess e _) = not (containsName name e)
    tailGo (Namespace bs) = all (\b -> not (containsName name (bindBody b))) bs
    tailGo (Record _ bs) = all (\b -> not (containsName name (bindBody b))) bs
    tailGo (Thunk e) = not (containsName name e)
    tailGo _ = True

    isSelfApp (Name n) = n == name
    isSelfApp (App fn _) = isSelfApp fn
    isSelfApp _ = False

    argsOk (Name _) = True
    argsOk (App fn arg) = argsOk fn && not (containsName name arg)
    argsOk _ = True

-- | Check if an expression contains a reference to the given name
containsName :: T.Text -> Expr -> Bool
containsName name = go
  where
    go (Name n) = n == name
    go (App fn arg) = go fn || go arg
    go (BinOp _ l r) = go l || go r
    go (Lam _ body) = go body
    go (Case scrut alts) = go scrut || any (\(Alt _ g body) -> maybe False go g || go body) alts
    go (With body bs) = go body || any (go . bindBody) bs
    go (Record _ bs) = any (go . bindBody) bs
    go (FieldAccess e _) = go e
    go (Thunk body) = go body
    go (ListLit es) = any go es
    go (Quote e) = go e
    go (Splice e) = go e
    go (Namespace bs) = any (go . bindBody) bs
    go _ = False

-- | Rename self-calls from oldName to newName
renameSelfCalls :: T.Text -> T.Text -> Expr -> Expr
renameSelfCalls oldName newName = go
  where
    go (Name n) | n == oldName = Name newName
    go (App fn arg) = App (go fn) (go arg)
    go (BinOp op l r) = BinOp op (go l) (go r)
    go (Lam p body) = Lam p (go body)
    go (Case scrut alts) = Case (go scrut) (map goA alts)
    go (With body bs) = With (go body) (map goB bs)
    go (Record tag bs) = Record tag (map goB bs)
    go (FieldAccess e fld) = FieldAccess (go e) fld
    go (Thunk body) = Thunk (go body)
    go (ListLit es) = ListLit (map go es)
    go (Quote e) = Quote (go e)
    go (Splice e) = Splice (go e)
    go e = e

    goB b = b { bindBody = go (bindBody b) }
    goA (Alt p g body) = Alt p (fmap go g) (go body)

-- ── Mutual Tail Call Optimization ──────────────────────────────────

-- | Find groups of mutually-recursive functions in a binding list.
-- Returns groups of 2+ functions that call each other in tail position only.
findMutualGroups :: [Binding] -> [[T.Text]]
findMutualGroups bs =
  let -- Only consider value bindings with lambda bodies
      candidates = [(bindName b, b) | b <- bs, bindDomain b == Value,
                    not (T.null (bindName b)),
                    let (ps, _) = unwrapLams' (bindBody b), not (null ps)]
      candNames = map fst candidates
      -- Build call graph: for each function, which other candidates does it call in tail position?
      callsOf name body =
        let (_, innerBody) = unwrapLams' body
        in [n | n <- candNames, n /= name, isTailRecursive n innerBody]
      edges = [(name, callsOf name (bindBody b)) | (name, b) <- candidates]
      -- Find connected components (simple: group functions that call each other)
      groups = findConnectedComponents edges
      -- Filter: only groups where every member calls at least one other member in tail position
      -- AND has no non-tail calls to any group member
      validGroup grp =
        length grp >= 2 &&
        all (\name -> case lookup name candidates of
          Just b ->
            let (_, innerBody) = unwrapLams' (bindBody b)
            in any (\other -> isTailRecursive other innerBody) (filter (/= name) grp)
               && all (\other -> not (hasNonTailSelfCalls other innerBody)) grp
          Nothing -> False) grp
  in filter validGroup groups

-- | Find connected components from a directed edge list (simple BFS/DFS)
findConnectedComponents :: [(T.Text, [T.Text])] -> [[T.Text]]
findConnectedComponents edges = go (map fst edges) []
  where
    -- Build undirected adjacency
    adjOf n = case lookup n edges of
      Just targets -> targets
      Nothing -> []

    go [] acc = acc
    go (n:rest) acc
      | any (n `elem`) acc = go rest acc
      | otherwise =
          let component = reachable [n] []
          in go rest (component : acc)

    reachable [] visited = nub visited
    reachable (n:queue) visited
      | n `elem` visited = reachable queue visited
      | otherwise =
          let neighbors = adjOf n
              -- Also find nodes that call n (reverse edges)
              callers = [name | (name, targets) <- edges, n `elem` targets]
              newNodes = filter (`notElem` visited) (neighbors ++ callers)
          in reachable (queue ++ newNodes) (n : visited)

-- | Apply mutual TCO groups to a binding list.
-- Returns (updated bindings, list of names that were handled).
applyMutualGroups :: [[T.Text]] -> [Binding] -> ([Binding], [T.Text])
applyMutualGroups groups bs = foldr applyGroup (bs, []) groups
  where
    applyGroup grp (curBs, handled) =
      let -- Get the bindings for this group, preserving order
          grpBs = [b | b <- curBs, bindName b `elem` grp]
          -- All must have at least 1 param
          paramCounts = [(bindName b, length (fst (unwrapLams' (bindBody b)))) | b <- grpBs]
          allHaveParams = all ((> 0) . snd) paramCounts
      in if not allHaveParams || length grpBs < 2
         then (curBs, handled)
         else let newBs = wrapMutualGroup grpBs curBs
              in (newBs, handled ++ map bindName grpBs)

-- | Wrap a group of mutually-recursive functions into a single dispatched function.
--
-- isEven n = n -> 0 = 1; _ = isOdd (n - 1)
-- isOdd n = n -> 0 = 0; _ = isEven (n - 1)
--
-- Becomes:
-- _isEven_isOdd_loop = \tag -> \n ->
--   tag -> 0 = (n -> 0 = 1; _ = _isEven_isOdd_loop 1 (n - 1))
--          1 = (n -> 0 = 0; _ = _isEven_isOdd_loop 0 (n - 1))
-- isEven = \n -> _isEven_isOdd_loop 0 n
-- isOdd = \n -> _isEven_isOdd_loop 1 n
wrapMutualGroup :: [Binding] -> [Binding] -> [Binding]
wrapMutualGroup grpBs allBs =
  let names = map bindName grpBs
      -- (named like the reducer's internal copies, _S<n>_..., so it is not
      -- listed among a script's results; after the group's first member,
      -- which is unique in its scope: all the names made long C names)
      loopName = "_S0_" <> head names <> "_loop" <> T.pack (show (length names))
      tagParam = "_mtag"

      -- The loop takes as many params as the largest member. They get fresh
      -- names (_mp0, _mp1, ...): renaming each member's params to another
      -- member's names one at a time would capture whenever the names are
      -- permuted (f a b vs g b a).
      arityOf b = length (fst (unwrapLams' (bindBody b)))
      maxArity = maximum (map arityOf grpBs)
      paramNames = [loopName <> "_p" <> T.pack (show i) | i <- [0 .. maxArity - 1]]
      params = [Binding { bindName = p, bindParams = [], bindBody = Name p
                        , bindDomain = Value, bindPos = Nothing } | p <- paramNames]

      -- Build tag->index mapping
      nameToTag = zip names [0::Int ..]

      -- Rename all mutual calls in each body to use the loop function with tag.
      -- Calls to functions with fewer args than maxArity are padded with IntLit 0.
      renameMutualCalls body =
        foldr (\(name, tag) b -> renameToTagged name loopName tag maxArity b) body nameToTag

      -- Build Case alts: one per function in the group
      tagAlts = [Alt (PLit (IntLit (fromIntegral tag)))
                     Nothing
                     (let (bParams, innerBody) = unwrapLams' (bindBody b)
                          bParamNames = map bindName bParams
                          -- Rename this function's params to canonical param names.
                          -- zip naturally truncates to the shorter list, so functions
                          -- with fewer params only substitute the ones they have.
                          renamed = foldr (\(from, to) e ->
                            if from /= to then substExpr from (Name to) e else e)
                            innerBody (zip bParamNames paramNames)
                      in renameMutualCalls renamed)
                | (b, (_, tag)) <- zip grpBs nameToTag]

      -- The dispatch body: tag -> 0 = body0; 1 = body1; ...
      dispatchBody = Case (Name tagParam) tagAlts

      -- Full loop function: \tag -> \p1 -> \p2 -> ... -> dispatch
      loopBody = Lam tagParam (wrapLams params dispatchBody)
      loopBinding = Binding
        { bindName = loopName
        , bindParams = []
        , bindBody = loopBody
        , bindDomain = Value
        , bindPos = Nothing
        }

      -- Wrapper for each original function: uses the function's own arity
      -- for lambda params, pads with dummy args (IntLit 0) to reach max arity
      mkWrapper name tag =
        let funcBinding = head [b | b <- grpBs, bindName b == name]
            (funcParams, _) = unwrapLams' (bindBody funcBinding)
            funcArity = length funcParams
            callArgs = IntLit (fromIntegral tag) :
                       map (Name . bindName) funcParams ++
                       replicate (maxArity - funcArity) (IntLit 0)
        in Binding
          { bindName = name
          , bindParams = []
          -- (the loop is one sibling binding: a copy inside each wrapper
          -- made the output grow with the square of the group's size)
          , bindBody = wrapLams funcParams (foldl App (Name loopName) callArgs)
          , bindDomain = Value
          , bindPos = Nothing
          }

      wrappers = [mkWrapper name tag | (name, tag) <- nameToTag]

      -- Replace original bindings with wrappers
      replaceBinding b = case lookup (bindName b) (zip names wrappers) of
        Just w  -> w
        Nothing -> b
      -- the loop goes just before the group's first member, so a value
      -- computed between the members and the end of a block can call them
      firstAt = length (takeWhile (\b -> bindName b `notElem` names) allBs)
      (before, after) = splitAt firstAt (map replaceBinding allBs)
  in before ++ [loopBinding] ++ after

-- | Rename calls to a function name into calls to a tagged loop function.
-- Pads calls with IntLit 0 when the call has fewer args than maxArity.
-- e.g. renameToTagged "isOdd" "_loop" 1 2 (App (Name "isOdd") x)
--   => App (App (App (Name "_loop") (IntLit 1)) x) (IntLit 0)
renameToTagged :: T.Text -> T.Text -> Int -> Int -> Expr -> Expr
renameToTagged oldName loopName tag maxArity = go
  where
    go e | Just args <- matchCall oldName e =
      let paddedArgs = map go args ++ replicate (maxArity - length args) (IntLit 0)
      in foldl App (Name loopName) (IntLit (fromIntegral tag) : paddedArgs)
    go (App fn arg) = App (go fn) (go arg)
    go (BinOp op l r) = BinOp op (go l) (go r)
    go (Lam p body) = Lam p (go body)
    go (Case scrut alts) = Case (go scrut) (map goA alts)
    go (With body bs) = With (go body) (map goB bs)
    go (Record t bs) = Record t (map goB bs)
    go (FieldAccess e fld) = FieldAccess (go e) fld
    go (Thunk body) = Thunk (go body)
    go (ListLit es) = ListLit (map go es)
    go e = e

    goB b = b { bindBody = go (bindBody b) }
    goA (Alt p g body) = Alt p (fmap go g) (go body)

    -- Match a call chain: App(App(Name n, a1), a2) → Just [a1, a2]
    matchCall n expr = go' expr []
      where
        go' (App f x) args = go' f (x : args)
        go' (Name n') args | n' == n, not (null args) = Just args
        go' _ _ = Nothing
