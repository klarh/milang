{-# LANGUAGE OverloadedStrings #-}
-- | `milang doc`: Markdown reference documentation for a module.
--
-- For each public top-level binding (names not starting with `_`), in
-- source order: its head as written (`name params`), its `::` and `:~`
-- annotations, and its documentation — the `:?` annotation if there is one,
-- otherwise the `--` comment lines directly above the binding (or above its
-- first annotation). The module's opening comment block becomes the intro.
module Core.Doc (renderDoc) where

import Data.Char (isSpace)
import Data.List (sortOn, nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Core.Syntax

renderDoc :: Text -> Bool -> Text -> Expr -> Text
renderDoc title includePrivate src prog =
  T.unlines (header ++ concatMap entry names)
  where
    srcLines = T.lines src
    lineAt n = if n >= 1 && n <= length srcLines then srcLines !! (n - 1) else ""
    bindings = case prog of
      Namespace bs -> bs
      _ -> []
    lineOf b = maybe maxBound srcLine (bindPos b)
    groups = Map.fromListWith (flip (++)) [(bindName b, [b]) | b <- bindings]
    isValue b = bindDomain b == Value || bindDomain b == Lazy
    public n = includePrivate || not ("_" `T.isPrefixOf` n)
    names = nub [ bindName b | b <- sortOn lineOf bindings, isValue b
                , public (bindName b), not (isImport (bindBody b))
                , not (T.null (bindName b)) ]

    intro = map stripComment (takeWhile isComment (dropWhile T.null srcLines))
    header = ["# " <> title, ""] ++ (if null intro then [] else fenceIndented (trimBlank intro) ++ [""])

    entry n =
      let bs = Map.findWithDefault [] n groups
          firstLine = minimum (map lineOf bs)
          valueB = head ([b | b <- bs, isValue b] ++ bs)
          annots = [ T.stripEnd (lineAt (lineOf b)) | b <- sortOn lineOf bs
                   , bindDomain b `elem` [Type, Trait] ]
          headLine = signature n (lineAt (lineOf valueB))
          docs = fenceIndented $ case [bindBody b | b <- bs, bindDomain b == Doc] of
            (d:_) -> renderDocExpr d
            [] -> commentsAbove firstLine
      in [ "## `" <> n <> "`", "", "```milang", headLine ] ++ annots ++ ["```", ""]
         ++ (if null docs then [] else docs ++ [""])

    -- `name p1 p2 = body` -> `name p1 p2`; a type declaration (capitalised
    -- name, e.g. `Shape = {Circle r; Rect w h}`) keeps its constructors
    signature n l =
      let (lhs, _) = T.breakOn "=" l
      in if isUpperName n then T.stripEnd l else T.stripEnd lhs
    isUpperName n = case T.uncons n of
      Just (c, _) -> c >= 'A' && c <= 'Z'
      Nothing -> False

    commentsAbove ln =
      trimBlank (reverse (map stripComment (takeWhile isComment
        [lineAt k | k <- [ln - 1, ln - 2 .. 1]])))

-- | Runs of indented lines (examples in comments) become code blocks,
-- with the common indentation removed.
fenceIndented :: [Text] -> [Text]
fenceIndented [] = []
fenceIndented ls@(l:rest)
  | indented l =
      let (block, after) = span (\x -> indented x || T.all isSpace x) ls
          block' = trimBlank block
          trailing = drop (length block') block
          margin = minimum [T.length (T.takeWhile (== ' ') x) | x <- block', not (T.all isSpace x)]
      in ["```milang"] ++ map (T.drop margin) block' ++ ["```"] ++ trailing ++ fenceIndented after
  | otherwise = l : fenceIndented rest
  where indented x = "  " `T.isPrefixOf` x && not (T.all isSpace x)

isComment :: Text -> Bool
isComment l = "--" `T.isPrefixOf` l

stripComment :: Text -> Text
stripComment l = let t = T.drop 2 l in if " " `T.isPrefixOf` t then T.drop 1 t else t

trimBlank :: [Text] -> [Text]
trimBlank = reverse . dropWhile (T.all isSpace) . reverse . dropWhile (T.all isSpace)

isImport :: Expr -> Bool
isImport e = case e of
  Import _ -> True
  App (App (Name "import'") _) _ -> True
  FieldAccess x _ -> isImport x
  _ -> False

-- | A :? value: a string, or a record with summary / params / returns (any
-- other fields are listed as they are).
renderDocExpr :: Expr -> [Text]
renderDocExpr (StringLit s) = trimBlank (T.lines s)
renderDocExpr (Record _ bs) =
  let field n = [bindBody b | b <- bs, bindName b == n]
      text e = case e of
        StringLit s -> T.strip s
        _ -> T.pack (prettyExpr 0 e)
      summary = concatMap renderDocExpr (field "summary")
      params = case field "params" of
        (Record _ ps : _) -> ["**Parameters**", ""]
          ++ ["- `" <> bindName p <> "`: " <> text (bindBody p) | p <- ps] ++ [""]
        _ -> []
      returns = case field "returns" of
        (r:_) -> ["**Returns:** " <> text r]
        [] -> []
      others = mapMaybe (\b -> if bindName b `elem` ["summary", "params", "returns"] then Nothing
                               else Just ("**" <> bindName b <> ":** " <> text (bindBody b))) bs
  in trimBlank (summary ++ [""] ++ params ++ returns ++ others)
renderDocExpr e = [T.pack (prettyExpr 0 e)]
