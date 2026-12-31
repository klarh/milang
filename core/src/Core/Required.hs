{-# LANGUAGE OverloadedStrings #-}
-- | Compile-time work the language requires, checked after reduction.
--
-- reflect needs its function at compile time: the reducer inlines a
-- function that reflects one of its parameters where it is given a
-- function there (see Reduce's reflectsIn), whatever its size or its other
-- arguments. Should a call of one still be left in the reduced program,
-- reflect would run when the program runs, on a closure, and fail: that is
-- a compile error here, at the binding holding the call, not a program
-- that fails when it reaches it.
module Core.Required (reflectLeftErrors) where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.List (isPrefixOf)
import Core.Syntax

-- | What a name in scope is, for this check: a function and the positions
-- of the parameters it reflects (none: not a function that reflects), or a
-- record (a module) of such
data Info = Fn [Int] | Rec (Map.Map Text Info) | Other

type Scope = Map.Map Text Info

-- | Calls left in the reduced program of a function that reflects a
-- parameter, given a function there: (where, message)
reflectLeftErrors :: Expr -> [(Maybe SrcPos, String)]
reflectLeftErrors (Namespace bs) =
  let sc = scopeOf Map.empty bs
  in [ (bindPos b, T.unpack (sourceName (bindName b)) ++ ": " ++ T.unpack fn
         ++ " reflects the function it is given, but the call was left for the program to run"
         ++ " (reflect needs the function at compile time; the call is kept where an argument"
         ++ " before it is a value computed at run time and the function is not inlined)")
     | b <- bs, bindDomain b `elem` [Value, Lazy]
     , maybe True (not . ("<" `isPrefixOf`) . srcFile) (bindPos b)
     , fn <- take 1 (calls sc (fnOf b)) ]
reflectLeftErrors _ = []

fnOf :: Binding -> Expr
fnOf b = foldr Lam (bindBody b) (bindParams b)

-- | A block's bindings in scope, over outer: each one's reflected
-- parameters found with the others' (three rounds: a chain of helpers
-- passing the function on; a cycle stays without, so as not to accuse)
scopeOf :: Scope -> [Binding] -> Scope
scopeOf outer bs = iterate step start !! 3
  where
    valueBs = [ b | b <- bs, bindDomain b `elem` [Value, Lazy] ]
    start = Map.union (Map.fromList [ (bindName b, shallow (fnOf b)) | b <- valueBs ]) outer
    step sc = Map.union (Map.fromList [ (bindName b, infoOf sc (fnOf b)) | b <- valueBs ]) outer
    shallow e = case e of
      Lam _ _ -> Fn []
      _ -> Other

-- | What an expression bound to a name is
infoOf :: Scope -> Expr -> Info
infoOf sc e = case e of
  Lam _ _ ->
    let (ps, body) = lams e
    in Fn [ i | (i, p) <- zip [0 ..] ps, reflectsParam sc p body ]
  With b bs -> infoOf (scopeOf sc bs) b
  Namespace bs -> recOf bs
  Record _ bs -> recOf bs
  _ -> Other
  where
    recOf bs = let sc' = scopeOf sc bs
               in Rec (Map.fromList [ (bindName b, Map.findWithDefault Other (bindName b) sc') | b <- bs ])

lams :: Expr -> ([Text], Expr)
lams (Lam p b) = let (ps, body) = lams b in (lamParamName p : ps, body)
lams e = ([], e)

-- | Whether body reflects parameter p: reflect p, or a call passing p
-- where the function called reflects
reflectsParam :: Scope -> Text -> Expr -> Bool
reflectsParam sc0 p = go sc0
  where
    go sc e = case e of
      App (Builtin "reflect") (Name n) | n == p -> True
      App (Name r) (Name n) | n == p, r == "reflect", Map.notMember "reflect" sc -> True
      App (App (Builtin "reflectWith") _) (Name n) | n == p -> True
      App (App (Name r) _) (Name n) | n == p, r == "reflectWith", Map.notMember "reflectWith" sc -> True
      Lam q b | lamParamName q == p -> False
              | otherwise -> go (Map.insert (lamParamName q) Other sc) b
      With b bs | any ((== p) . bindName) bs -> False
                | otherwise -> let sc' = scopeOf sc bs
                               in go sc' b || any (go sc' . fnOf) bs
      Quote _ -> False
      _ | (hd, args@(_ : _)) <- spine e, Just (Fn rs) <- infoAt sc hd
        , or [ isP a | (i, a) <- zip [0 ..] args, i `elem` rs ] -> True
        | otherwise -> any (go sc) (children e)
    isP a = case a of
      Name n -> n == p
      _ -> False

-- | Calls in e of a function reflecting a parameter that is given a
-- function there: the functions called
calls :: Scope -> Expr -> [Text]
calls sc e = case e of
  Lam q b -> calls (Map.insert (lamParamName q) Other sc) b
  With b bs -> let sc' = scopeOf sc bs in calls sc' b ++ concatMap (calls sc' . fnOf) bs
  Namespace bs -> let sc' = scopeOf sc bs in concatMap (calls sc' . fnOf) bs
  Quote _ -> []
  _ | (hd, args@(_ : _)) <- spine e, Just (Fn rs) <- infoAt sc hd
    , or [ isFn a | (i, a) <- zip [0 ..] args, i `elem` rs ] ->
        nameOf hd : concatMap (calls sc) args
    | otherwise -> concatMap (calls sc) (children e)
  where
    -- (a function as written, or a name bound to one; a parameter is not:
    -- the function holding it reflects it, and is checked where it is used)
    isFn a = case a of
      Lam _ _ -> True
      With (Lam _ _) _ -> True
      Name n | Just (Fn _) <- Map.lookup n sc -> True
      _ -> False
    nameOf hd = case hd of
      Name n -> sourceName n
      FieldAccess (Name m) f -> sourceName m <> "." <> f
      _ -> "a function"

infoAt :: Scope -> Expr -> Maybe Info
infoAt sc hd = case hd of
  Name n -> Map.lookup n sc
  FieldAccess r f | Just (Rec fs) <- infoAt sc r -> Map.lookup f fs
  _ -> Nothing

spine :: Expr -> (Expr, [Expr])
spine = go []
  where go acc (App f x) = go (x : acc) f
        go acc f = (f, acc)

-- (the parts of an expression, with a binding's parameters as lambdas)
children :: Expr -> [Expr]
children e = case e of
  Record _ bs -> map fnOf bs
  Namespace bs -> map fnOf bs
  With b bs -> b : map fnOf bs
  _ -> exprChildren e

-- | A binding's name as written (without the prefix of the compiler's
-- copies of modules' bindings: _S<n>_, _S<n>_M_)
sourceName :: Text -> Text
sourceName n = case T.stripPrefix "_S" n of
  Just rest | (ds, r) <- T.span (`elem` ['0' .. '9']) rest, not (T.null ds), Just r' <- T.stripPrefix "_" r ->
    sourceName (maybe r' id (T.stripPrefix "M_" r'))
  _ -> n
