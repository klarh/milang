{-# LANGUAGE OverloadedStrings #-}
-- | Measurements of a program before reduction (MILANG_STATS=FILE, which
-- each build appends to as TSV): for each function binding, its size,
-- arity, how often it is named in the program, how many bindings share its
-- name (its uses are its own only when 1: they are counted by name), and
-- how often its body names itself. For tuning the reducer.
module Core.Stats (programStats, statsHeader) where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Core.Syntax

-- | One line per function binding: path, size, arity, uses in the
-- program (by name), self-calls in its body
programStats :: Expr -> [Text]
programStats prog =
  [ T.intercalate "\t" [path, tshow sz, tshow ar, tshow (Map.findWithDefault 0 n uses), tshow (Map.findWithDefault 0 n defs), tshow self]
  | (path, n, sz, ar, self) <- all_ ]
  where
    all_ = fns "" prog
    uses = Map.fromListWith (+) [ (n, 1 :: Int) | n <- names prog ]
    defs = Map.fromListWith (+) [ (n, 1 :: Int) | (_, n, _, _, _) <- all_ ]
    tshow :: Show a => a -> Text
    tshow = T.pack . show

-- | The columns, after the file's
statsHeader :: Text
statsHeader = "file\tbinding\tsize\tarity\tuses\tsameName\tselfCalls"

-- | Every function binding: (path, name, size, arity, self-calls)
fns :: Text -> Expr -> [(Text, Text, Int, Int, Int)]
fns pre e = case e of
  Namespace bs -> concatMap bind bs
  Record _ bs -> concatMap bind bs
  With b bs -> fns pre b ++ concatMap bind bs
  _ -> concatMap (fns pre) (exprChildren e)
  where
    bind b
      | bindDomain b `notElem` [Value, Lazy] = []
      | otherwise =
          let (ps, body) = lams (bindParams b) (bindBody b)
              path = if T.null pre then bindName b else pre <> "." <> bindName b
              me = [ (path, bindName b, size body, length ps, length (filter (== bindName b) (names body)))
                   | not (null ps) ]
          in me ++ fns path body
    lams ps (Lam p b) = lams (ps ++ [p]) b
    lams ps b = (ps, b)

-- | The names an expression uses: names and fields read
names :: Expr -> [Text]
names e = case e of
  Name n -> [n]
  FieldAccess x f -> f : names x
  _ -> concatMap names (exprChildren e)

size :: Expr -> Int
size e = 1 + sum (map size (exprChildren e))
