{-# LANGUAGE OverloadedStrings #-}
-- | milang fmt: a layout-preserving source formatter.
--
-- It keeps the author's lines and comments and changes only whitespace:
--
-- * indentation: each block is indented two spaces past the one it is in
--   (lines continued with a trailing @\\@ keep their offset from the line
--   they continue);
-- * within a line: runs of spaces become one; a comma is followed by one
--   space and not preceded by any; no spaces just inside @( [@ or @) ]@;
--   no trailing whitespace (the gap before a trailing comment is kept, so
--   aligned comments stay aligned);
-- * blank lines: at most one in a row, none at the start or end; the file
--   ends with a newline.
--
-- String literals and comments are never changed, and lines inside a
-- multi-line string or block comment are left as they are. The caller
-- checks that the formatted source parses to the same program
-- ('sameProgram') before using it.
module Core.Format (formatSource, sameProgram) where

import Data.Char (isSpace)
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

import Core.Syntax

-- ── Lexing lines ────────────────────────────────────────────────────

-- | What a line starts inside of: nothing, a string, or block comments
-- (their nesting depth).
data St = InCode | InStr | InBlock !Int deriving Eq

-- | Pieces of a line: code, a string literal (with its quotes), a block
-- comment, and a trailing line comment.
data Seg = Code String | Lit String | BCom String | LCom String

opChars :: String
opChars = "+-*/^<>=!&|@%~?."

-- | Split a line into pieces, given the state it starts in; also the
-- state the next line starts in.
lexLine :: St -> String -> ([Seg], St)
lexLine st0 = go st0 ""
  where
    flush acc segs = if null acc then segs else Code (reverse acc) : segs
    go InCode acc s = case s of
      [] -> (flush acc [], InCode)
      ('"' : r) -> let (lit, st', rest) = str "\"" r
                       (segs, stE) = go' st' rest
                   in (flush acc (Lit lit : segs), stE)
      ('/' : '*' : r) -> let (com, st', rest) = blk 1 "*/" r
                             (segs, stE) = go' st' rest
                         in (flush acc (BCom com : segs), stE)
      ('-' : '-' : r) | not (precededByOp acc) -> (flush acc [LCom ("--" ++ r)], InCode)
      (c : r) -> go InCode (c : acc) r
    go st acc s = -- (only at the start of a line)
      case st of
        InStr -> let (lit, st', rest) = str "" s
                     (segs, stE) = go' st' rest
                 in (Lit lit : segs, stE)
        InBlock d -> let (com, st', rest) = blk d "" s
                         (segs, stE) = go' st' rest
                     in (BCom com : segs, stE)
        InCode -> go InCode acc s
    go' st rest = case st of
      InCode -> go InCode "" rest
      _ -> ([], st)   -- (the line ended inside it)
    precededByOp acc = case acc of
      (c : _) -> c `elem` opChars
      [] -> False
    -- a string literal's text up to its closing quote (escapes skipped)
    str acc s = case s of
      [] -> (reverse acc, InStr, [])
      ('\\' : c : r) -> str (c : '\\' : acc) r
      ('"' : r) -> (reverse ('"' : acc), InCode, r)
      (c : r) -> str (c : acc) r
    -- a block comment's text up to where its nesting ends
    blk :: Int -> String -> String -> (String, St, String)
    blk d acc s = case s of
      [] -> (reverse acc, InBlock d, [])
      ('/' : '*' : r) -> blk (d + 1) ('*' : '/' : acc) r
      ('*' : '/' : r) | d == 1 -> (reverse ('/' : '*' : acc), InCode, r)
                      | otherwise -> blk (d - 1) ('/' : '*' : acc) r
      (c : r) -> blk d (c : acc) r

-- ── Lines ───────────────────────────────────────────────────────────

data Line
  = Verbatim String          -- ^ begins inside a string or block comment
  | Blank
  | CommentOnly !Int String  -- ^ original column, the text after indentation
  | CodeLine !Int [Seg] Bool -- ^ original column, pieces, whether the next
                             --   line continues it (a trailing @\\@, or
                             --   brackets left open)

-- | The column of the first non-blank character (tabs to multiples of 8,
-- as the parser counts them).
indentOf :: String -> (Int, String)
indentOf = go 0
  where
    go n (' ' : r) = go (n + 1) r
    go n ('\t' : r) = go ((n `div` 8 + 1) * 8) r
    go n r = (n, r)

classify :: [String] -> [Line]
classify = go InCode 0
  where
    -- (depth: brackets open at the start of the line)
    go _ _ [] = []
    go st depth (l : ls)
      | st /= InCode = let (_, st') = lexLine st l in Verbatim l : go st' depth ls
      | all isSpace l = Blank : go st depth ls
      | otherwise =
          let (col, rest) = indentOf l
              (segs, st') = lexLine InCode rest
              depth' = max 0 (depth + sum [opens c | Code c <- segs])
              line = case segs of
                (LCom _ : _) -> CommentOnly col rest
                (BCom _ : more) | all isComment more -> CommentOnly col rest
                _ -> CodeLine col segs (continues segs || depth' > 0)
          in line : go st' depth' ls
    opens = sum . map (\c -> if c `elem` ("([{" :: String) then 1
                             else if c `elem` (")]}" :: String) then -1 else 0)
    isComment (BCom _) = True
    isComment (LCom _) = True
    isComment (Code c) = all isSpace c
    isComment _ = False
    continues segs = case reverse segs of
      (Code c : _) -> case dropWhile isSpace (reverse c) of
        ('\\' : _) -> True
        _ -> False
      _ -> False

-- | New indentation for each line: a stack of (original, new) columns of
-- the lines enclosing it, each a block two spaces in from the one before.
-- A line that continues a statement (after a @\\@ or inside its brackets)
-- keeps its original offset from the statement's first line. A comment line
-- is placed as a code line at its column would be (column 0 stays there).
reindent :: [Line] -> [Maybe Int]
reindent = go [] Nothing False
  where
    go _ _ _ [] = []
    go stack start cont (l : ls) = case l of
      CodeLine col _ endsCont
        | cont, Just (so, sn) <- start ->
            Just (max 0 (sn + col - so)) : go stack start endsCont ls
        | otherwise ->
            let (new, stack') = place col stack
            in Just new : go stack' (Just (col, new)) endsCont ls
      CommentOnly col _
        | cont, Just (so, sn) <- start -> Just (max 0 (sn + col - so)) : go stack start cont ls
        | col == 0 -> Just 0 : go stack start cont ls
        | otherwise -> Just (fst (place col stack)) : go stack start cont ls
      _ -> Nothing : go stack start cont ls
    place col stack =
      let stack' = dropWhile ((> col) . fst) stack
      in case stack' of
           ((o, n) : _) | o == col -> (n, stack')
           ((_, n) : _) -> (n + 2, (col, n + 2) : stack')
           [] -> (col, [(col, col)])

-- ── Within a line ───────────────────────────────────────────────────

-- | Normalize the spaces in a code line's pieces: strings and comments
-- stand in as single placeholder characters while the code is changed.
normalizeCode :: [Seg] -> String
normalizeCode segs =
  let (body, trailing) = case reverse segs of
        (LCom c : rest) -> (reverse rest, Just c)
        (BCom c : rest@(Code _ : _)) -> (reverse rest, Just c)
        (Code w : BCom c : rest@(Code _ : _)) | all isSpace w -> (reverse rest, Just c)
        _ -> (segs, Nothing)
      held = Map.fromList (zip [0 :: Int ..] [t | s <- body, Just t <- [opaque s]])
      flat = snd (foldl' place (0 :: Int, "") body)
      place (i, acc) s = case s of
        Code c -> (i, acc ++ c)
        _ -> (i + 1, acc ++ [toEnum (0xE000 + i)])
      tidy = trimEnd . spacing . collapse $ flat
      restored = concatMap (\c -> let k = fromEnum c - 0xE000
                                  in if k >= 0 && k < 0x1000
                                       then Map.findWithDefault [c] k held else [c]) tidy
      gap = case reverse flat of
        r -> max 1 (length (takeWhile isSpace r))
  in case trailing of
       Nothing -> restored
       Just c | null restored -> c
              | otherwise -> restored ++ replicate gap ' ' ++ c
  where
    opaque (Lit t) = Just t
    opaque (BCom t) = Just t
    opaque _ = Nothing

-- | Runs of spaces and tabs become one space.
collapse :: String -> String
collapse (c : r) | isSpace c = ' ' : collapse (dropWhile isSpace r)
collapse (c : r) = c : collapse r
collapse [] = []

-- | Commas, and the insides of parentheses and brackets.
spacing :: String -> String
spacing s = case s of
  (' ' : ',' : r) -> spacing (',' : r)
  (',' : ' ' : r) -> ',' : ' ' : spacing r
  (',' : r@(c : _)) | c `notElem` (")]," :: String) -> ',' : ' ' : spacing r
  (o : ' ' : r) | o `elem` ("([" :: String), r /= "\\" -> spacing (o : r)
  (' ' : c : r) | c `elem` (")]" :: String) -> spacing (c : r)
  (c : r) -> c : spacing r
  [] -> []

trimEnd :: String -> String
trimEnd = reverse . dropWhile isSpace . reverse

-- ── Whole files ─────────────────────────────────────────────────────

formatSource :: Text -> Text
formatSource src =
  let rawLines = map (T.unpack . T.dropWhileEnd (== '\r')) (T.lines src)
      ls = classify rawLines
      news = reindent ls
      out = zipWith render ls news
      render l new = case l of
        Verbatim s -> Just s
        Blank -> Nothing
        CommentOnly _ t -> Just (replicate (maybe 0 id new) ' ' ++ trimEnd t)
        CodeLine _ segs _ -> Just (replicate (maybe 0 id new) ' ' ++ normalizeCode segs)
      -- (blank lines: at most one in a row, none first or last; a blank
      -- line inside a string is Verbatim, so it stays)
      squeeze = go True
        where
          go _ [] = []
          go prevBlank (Nothing : r)
            | prevBlank = go True r
            | otherwise = case dropWhile (== Nothing) r of
                [] -> []
                _ -> "" : go True r
          go _ (Just s : r) = s : go False r
  in T.pack (unlines (squeeze out))

-- ── Checking ────────────────────────────────────────────────────────

-- | Whether two parses are the same program: positions aside, and the
-- names the parser makes from source offsets (_stmt_N, _destruct_N)
-- numbered by first appearance.
sameProgram :: Expr -> Expr -> Bool
sameProgram a b = canon a == canon b
  where
    canon = renumber . T.pack . show . noPos

noPos :: Expr -> Expr
noPos e = case e of
  BinOp op l r -> BinOp op (noPos l) (noPos r)
  App f x -> App (noPos f) (noPos x)
  Lam p body -> Lam p (noPos body)
  Record tag bs -> Record tag (map noPosB bs)
  FieldAccess x f -> FieldAccess (noPos x) f
  Namespace bs -> Namespace (map noPosB bs)
  Case s alts -> Case (noPos s) [Alt p (fmap noPos g) (noPos x) | Alt p g x <- alts]
  Thunk x -> Thunk (noPos x)
  ListLit es -> ListLit (map noPos es)
  With body bs -> With (noPos body) (map noPosB bs)
  Quote x -> Quote (noPos x)
  Splice x -> Splice (noPos x)
  _ -> e
  where noPosB bd = bd { bindBody = noPos (bindBody bd), bindPos = Nothing }

-- | _stmt_123 and _destruct_45 become _stmt_#0, _destruct_#1, ... in order.
renumber :: Text -> Text
renumber t0 = T.concat (go Map.empty t0)
  where
    go seen t = case T.breakOn "_" t of
      (pre, rest)
        | T.null rest -> [pre]
        | Just (kind, digits, after) <- generated rest ->
            let key = kind <> digits
                (n, seen') = case Map.lookup key seen of
                  Just k -> (k, seen)
                  Nothing -> let k = Map.size seen in (k, Map.insert key k seen)
            in pre : kind <> "#" <> T.pack (show n) : go seen' after
        | otherwise -> pre : "_" : go seen (T.drop 1 rest)
    generated r = firstJust
      [ case T.stripPrefix k r of
          Just more | (ds, after) <- T.span (`elem` ['0' .. '9']) more, not (T.null ds) -> Just (k, ds, after)
          _ -> Nothing
      | k <- ["_stmt_", "_destruct_"] ]
    firstJust xs = case [x | Just x <- xs] of
      (x : _) -> Just x
      [] -> Nothing
