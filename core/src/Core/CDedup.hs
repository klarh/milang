{-# LANGUAGE OverloadedStrings #-}
-- | Merging identical functions in generated C.
--
-- Inlining makes many copies of the same code: every copy of an inlined
-- function that builds a closure gets a C function (and environment struct)
-- of its own, identical but for the numbers in its names. This pass finds
-- functions and structs that are the same once their local names are
-- numbered in order of appearance and the functions and structs they use
-- are replaced by the ones those were merged into, keeps the first of each
-- group, and points every use at it. It repeats until nothing more merges,
-- so a function differing from another only in which copy of a helper it
-- calls merges once the helpers have.
module Core.CDedup (dedupeC) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Char (isAlphaNum, isDigit, isAlpha)
import Data.List (foldl')
import Data.Text (Text)
import qualified Data.Text as T

data Tok = TId !Text !Bool   -- identifier; True: a field name (after . or ->)
         | TOther !Text

data Kind = KFun | KStruct | KOther deriving (Eq, Ord)

data Item = Item { itKind :: !Kind, itName :: !Text, itToks :: [Tok] }

-- | dedupeC globals defs main: the definitions with duplicates merged, and
-- main with its uses pointed at what they were merged into. globals is C
-- declared before the definitions (tags, field name arrays): names in it
-- are not local.
dedupeC :: Text -> Text -> Text -> (Text, Text)
dedupeC globalsText defs mainCode =
  let items = splitItems defs
      globals = Set.unions
        [ identSet globalsText
        , Set.fromList [ itName it | it <- items, itKind it /= KOther ]
        , Set.unions [ declared (itToks it) | it <- items, itKind it == KOther ] ]
      merged = mergeLoop globals items Map.empty
      find n = case Map.lookup n merged of
        Just r | r /= n -> find r
        _ -> n
      render toks = T.concat [ case t of
                                 TOther o -> o
                                 TId i True -> i
                                 TId i False -> find i
                             | t <- toks ]
      kept = [ render (itToks it) | it <- items
             , itKind it == KOther || find (itName it) == itName it ]
  in if Map.null merged then (defs, mainCode)
     else (T.intercalate "\n" kept, render (tokenize mainCode))

mergeLoop :: Set.Set Text -> [Item] -> Map.Map Text Text -> Map.Map Text Text
mergeLoop globals items merged =
  let find n = case Map.lookup n merged of
        Just r | r /= n -> find r
        _ -> n
      live = [ it | it <- items, itKind it /= KOther, find (itName it) == itName it ]
      step (reps, new) it =
        let k = (itKind it, itemKey globals find it)
        in case Map.lookup k reps of
             Just r -> (reps, Map.insert (itName it) r new)
             Nothing -> (Map.insert k (itName it) reps, new)
      (_, newMerges) = foldl' step (Map.empty, Map.empty) live
  in if Map.null newMerges then merged
     else mergeLoop globals items (Map.union newMerges merged)

-- | What two items must agree on to be merged: the text with the item's own
-- name, the names of merged functions and structs replaced, and (in a
-- function) local names numbered in order of first appearance.
itemKey :: Set.Set Text -> (Text -> Text) -> Item -> Text
itemKey globals find it = T.concat (go Map.empty (itToks it))
  where
    renumber = itKind it == KFun
    go _ [] = []
    go locals (t : ts) = case t of
      TOther o -> o : go locals ts
      TId i True -> i : go locals ts
      TId i False
        | i == itName it -> "@self" : go locals ts
        | Set.member i globals -> find i : go locals ts
        | renumber && isLocal i -> case Map.lookup i locals of
            Just l -> l : go locals ts
            Nothing -> let l = T.pack ("@" ++ show (Map.size locals))
                       in l : go (Map.insert i l locals) ts
        | otherwise -> i : go locals ts
    isLocal i = "_" `T.isPrefixOf` i && not ("__" `T.isPrefixOf` i) && T.any isDigit i

-- | The names a line outside functions declares: a prototype's function
-- (not its parameters), or every name in any other line.
declared :: [Tok] -> Set.Set Text
declared toks = case break isParen toks of
  (before, _ : _) -> Set.fromList (take 1 (reverse [ t | TId t False <- before ]))
  _ -> Set.fromList [ t | TId t _ <- toks ]
  where isParen (TOther o) = "(" `T.isPrefixOf` o
        isParen _ = False

identSet :: Text -> Set.Set Text
identSet t = Set.fromList [ i | TId i _ <- tokenize t ]

-- | The definitions, item by item: an environment struct (typedef struct
-- { ... } name;), a function (static ... name(...) { ... }), or any other
-- line (prototypes, globals).
splitItems :: Text -> [Item]
splitItems = go . T.lines
  where
    go [] = []
    go (l : ls)
      | "typedef struct {" `T.isPrefixOf` l =
          let (body, rest) = break isStructEnd ls
          in case rest of
               (end : rest') ->
                 let txt = T.intercalate "\n" (l : body ++ [end])
                 in Item KStruct (structName end) (tokenize txt) : go rest'
               [] -> other l : go ls
      | "static " `T.isPrefixOf` l, "{" `T.isSuffixOf` l, T.any (== '(') l =
          let (body, rest) = break (== "}") ls
          in case rest of
               (end : rest') ->
                 let txt = T.intercalate "\n" (l : body ++ [end])
                 in Item KFun (funName l) (tokenize txt) : go rest'
               [] -> other l : go ls
      | otherwise = other l : go ls
    other l = Item KOther "" (tokenize l)
    isStructEnd x = "} " `T.isPrefixOf` x && ";" `T.isSuffixOf` x
    structName x = T.strip (T.dropEnd 1 (T.drop 2 x))
    funName l = lastIdent (T.takeWhile (/= '(') l)
    lastIdent s = T.takeWhileEnd (\c -> isAlphaNum c || c == '_') (T.stripEnd s)

-- | Identifiers and everything else; string and character literals are
-- kept whole (their contents are not names).
tokenize :: Text -> [Tok]
tokenize = go False
  where
    go afterDot t = case T.uncons t of
      Nothing -> []
      Just (c, rest)
        | isAlpha c || c == '_' ->
            let (i, rest') = T.span (\x -> isAlphaNum x || x == '_') t
            in TId i afterDot : go False rest'
        | c == '"' || c == '\'' ->
            let n = literalLength c rest
                (lit, rest') = T.splitAt (n + 1) t
            in TOther lit : go False rest'
        | c == '/', Just ('/', _) <- T.uncons rest ->
            let (cmt, rest') = T.break (== '\n') t
            in TOther cmt : go False rest'
        | c == '/', Just ('*', _) <- T.uncons rest ->
            let (body, after) = T.breakOn "*/" (T.drop 2 t)
            in TOther (T.concat ["/*", body, T.take 2 after]) : go False (T.drop 2 after)
        | c == '.' -> TOther "." : go True rest
        | c == '-', Just ('>', rest') <- T.uncons rest -> TOther "->" : go True rest'
        | isDigit c ->
            let (num, rest') = T.span (\x -> isAlphaNum x || x == '.') t
            in TOther num : go False rest'
        | otherwise ->
            let (o, rest') = T.span (\x -> not (isAlpha x || x == '_' || x == '"' || x == '\'' || x == '.' || x == '-' || x == '/' || isDigit x)) rest
            in TOther (T.cons c o) : go False rest'
    -- the length of a literal's body and closing quote, after its opening one
    literalLength q s = lenFrom 0 s
      where
        lenFrom n x = case T.uncons x of
          Nothing -> n
          Just ('\\', x') -> case T.uncons x' of
            Just (_, x'') -> lenFrom (n + 2) x''
            Nothing -> n + 1
          Just (ch, x') | ch == q -> n + 1
                        | otherwise -> lenFrom (n + 1) x'
