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
module Core.CDedup (dedupeC, Item(..), Kind(..), splitItems) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Bits (xor)
import Data.Char (isAlphaNum, isDigit, isAlpha, ord)
import Data.List (foldl')
import Data.Text (Text)
import qualified Data.Text as T

data Tok = TId !Text !Bool   -- identifier; True: a field name (after . or ->)
         | TOther !Text

data Kind = KFun | KStruct | KOther deriving (Eq, Ord)

data Item = Item { itKind :: !Kind, itName :: !Text, itText :: !Text }

-- | An item's tokens, made where they are used (not kept: for a large
-- program, holding them all is gigabytes the collector copies)
itToks :: Item -> [Tok]
itToks = tokenize . itText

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
      merged = mergeLoop globals items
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

-- | The merges: each function or struct merged away, to the one it was
-- merged into. An item's key is its text with the names of
-- functions and structs it uses resolved; that text is made once, those
-- names kept aside, and after the first round only items using a name
-- just merged are keyed again. Of items with one key the first is kept.
mergeLoop :: Set.Set Text -> [Item] -> Map.Map Text Text
mergeLoop globals items = rounds reps0 keys0 members1 Map.empty new0
  where
    ps = [ (ix, it, sk) | (ix, it) <- zip [0 :: Int ..] items, itKind it /= KOther
                        , let sk = skeleton globals it ]
    byName = Map.fromList [ (itName it, p) | p@(_, it, _) <- ps ]
    users = Map.fromListWith (++) [ (r, [itName it]) | (_, it, (_, _, refs)) <- ps
                                  , r <- Set.toList (Set.fromList refs) ]
    members0 = Map.fromList [ (itName it, [itName it]) | (_, it, _) <- ps ]
    keyOf merged (_, it, (sk, h, refs)) = (itKind it, h, map (resolve merged) refs, sk)
    -- items keyed in order: one whose key an earlier one has is merged into
    -- that one; one earlier than the item holding its key takes its place
    place merged (reps, keys, members, new) p@(ix, it, _) =
      let k = keyOf merged p
          n = itName it
      in case Map.lookup k reps of
           Just r | Just (rix, _, _) <- Map.lookup r byName, rix > ix ->
             ( Map.insert k n reps, Map.insert n k (Map.delete r keys)
             , absorb n r members, (r, n, Map.findWithDefault [r] r members) : new )
           Just r -> (reps, keys, absorb r n members, (n, r, Map.findWithDefault [n] n members) : new)
           Nothing -> (Map.insert k n reps, Map.insert n k keys, members, new)
    absorb into from members =
      Map.insertWith (++) into (Map.findWithDefault [] from members) (Map.delete from members)
    (reps0, keys0, members1, new0) = foldl' (place Map.empty) (Map.empty, Map.empty, members0, []) ps
    rounds reps keys members merged new
      | null new = merged
      | otherwise =
          let merged' = foldl' (\m (a, b, _) -> Map.insert a b m) merged (reverse new)
              -- (what was merged away: every name now resolved differently)
              moved = concat [ ms | (_, _, ms) <- new ]
              live n = resolve merged' n == n
              again = [ p | n <- Set.toList (Set.fromList (concat [ Map.findWithDefault [] m users | m <- moved ]))
                          , live n, Just p <- [Map.lookup n byName] ]
              ordered = map snd (Map.toAscList (Map.fromList [ (ix, p) | p@(ix, _, _) <- again ]))
              reps1 = foldl' (\r (_, it, _) -> case Map.lookup (itName it) keys of
                                Just k | Map.lookup k r == Just (itName it) -> Map.delete k r
                                _ -> r) reps ordered
              keys1 = foldl' (\m (_, it, _) -> Map.delete (itName it) m) keys ordered
              (reps2, keys2, members2, new2) = foldl' (place merged') (reps1, keys1, members, []) ordered
          in rounds reps2 keys2 members2 merged' new2

resolve :: Map.Map Text Text -> Text -> Text
resolve merged n = case Map.lookup n merged of
  Just r | r /= n -> resolve merged r
  _ -> n

-- | What two items must agree on to be merged, but for the functions and
-- structs they use: the text with the item's own name replaced and (in a
-- function) local names numbered in order of first appearance; each name
-- of a function or struct left out (a \1 in its place) and listed, in
-- order; and a hash of the text.
skeleton :: Set.Set Text -> Item -> (Text, Int, [Text])
skeleton globals it =
  let (parts, refs) = go Map.empty (itToks it)
      txt = T.concat parts
  in (txt, T.foldl' (\h c -> (h * 16777619) `xor` ord c) 2166136261 txt, refs)
  where
    renumber = itKind it == KFun
    keep x (xs, rs) = (x : xs, rs)
    go _ [] = ([], [])
    go locals (t : ts) = case t of
      TOther o -> keep o (go locals ts)
      TId i True -> keep i (go locals ts)
      TId i False
        | i == itName it -> keep "@self" (go locals ts)
        | Set.member i globals -> let (xs, rs) = go locals ts in ("\1" : xs, i : rs)
        | renumber && isLocal i -> case Map.lookup i locals of
            Just l -> keep l (go locals ts)
            Nothing -> let l = T.pack ("@" ++ show (Map.size locals))
                       in keep l (go (Map.insert i l locals) ts)
        | otherwise -> keep i (go locals ts)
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
                 in Item KStruct (structName end) txt : go rest'
               [] -> other l : go ls
      | "static " `T.isPrefixOf` l, "{" `T.isSuffixOf` l, T.any (== '(') l =
          let (body, rest) = break (== "}") ls
          in case rest of
               (end : rest') ->
                 let txt = T.intercalate "\n" (l : body ++ [end])
                 in Item KFun (funName l) txt : go rest'
               [] -> other l : go ls
      | otherwise = other l : go ls
    other l = Item KOther "" l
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
            -- (a slice of t, as the other tokens are: not copied)
            in TOther (T.take (T.length o + 1) t) : go False rest'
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
