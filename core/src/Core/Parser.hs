{-# LANGUAGE OverloadedStrings #-}
module Core.Parser (parseProgram, parseProgramWith, parseExpr) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Char (isUpper, isDigit)
import Data.Void (Void)
import Data.Maybe (fromMaybe)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Control.Monad.Reader (runReader, asks, local)
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L
import Control.Monad (void, when)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)

import Core.Syntax
import Core.Lexer (Parser, Assoc(..), OpTable, PEnv(..), withFold, sc, scn, lexeme, symbol, decimal, float)

-- ── Entry points ──────────────────────────────────────────────────

parseProgram :: String -> Text -> Either (ParseErrorBundle Text Void) Expr
parseProgram = parseProgramWith Map.empty

-- | Parse with extra operator fixities (e.g. from imported modules); the
-- file's own :! declarations take precedence over them.
parseProgramWith :: OpTable -> String -> Text -> Either (ParseErrorBundle Text Void) Expr
parseProgramWith extra name src =
  let (opTable, warnings) = scanParseDecls src
  in unsafePerformIO (mapM_ (hPutStrLn stderr) warnings) `seq`
     runReader (runParserT (scn *> pProgram <* eof) name src) (PEnv (Map.union opTable extra) Nothing)

parseExpr :: String -> Text -> Either (ParseErrorBundle Text Void) Expr
parseExpr name src =
  runReader (runParserT (sc *> pExpr <* eof) name src) (PEnv Map.empty Nothing)

-- Pre-scan for :! parse declarations. Returns table + any warnings.
scanParseDecls :: Text -> (OpTable, [String])
scanParseDecls src =
  let numberedLines = zip [1::Int ..] (T.lines src)
      (results, warns) = foldl go ([], []) numberedLines
  in (Map.fromList results, warns)
  where
    go (acc, ws) (lineNum, line) =
      let stripped = T.strip line
      in case T.stripPrefix "(" stripped of
           Just rest -> case T.breakOn ")" rest of
             (op, afterOp) | not (T.null op) && not (T.null afterOp) ->
               let afterClose = T.strip (T.drop 1 afterOp)
               in case T.stripPrefix ":!" afterClose of
                    Just declBody -> case parseOpDecl op (T.strip declBody) of
                      Just entry@(opName, _) ->
                        let dupWarn = case lookup opName acc of
                              Just _ -> ["warning: duplicate operator declaration for (" <> T.unpack opName <> ") at line " <> show lineNum <> " (overrides previous)"]
                              Nothing -> []
                        in (entry : acc, ws ++ dupWarn)
                      Nothing ->
                        (acc, ws ++ ["warning: malformed :! declaration for (" <> T.unpack op <> ") at line " <> show lineNum <> " (need prec or assoc field)"])
                    Nothing -> (acc, ws)
             _ -> (acc, ws)
           Nothing -> (acc, ws)

    parseOpDecl op body =
      let prec = extractField "prec" body >>= readInt
          assoc = extractField "assoc" body >>= readAssoc
      in case (prec, assoc) of
           (Just p, Just a)  -> Just (op, (p, a))
           (Just p, Nothing) -> Just (op, (p, LeftAssoc))
           (Nothing, Just a) -> Just (op, (50, a))
           _                 -> Nothing

    extractField key txt =
      case T.breakOn (key <> " = ") txt of
        (_, rest) | not (T.null rest) ->
          let afterEq = T.drop (T.length key + 3) rest
          in Just . T.strip $ T.takeWhile (\c -> c /= ';' && c /= '}' && c /= ')' && c /= '\n') afterEq
        _ -> Nothing

    readInt t = case reads (T.unpack t) of { [(n,_)] -> Just n; _ -> Nothing }
    readAssoc t
      | T.isPrefixOf "Right" t || T.isPrefixOf "right" t = Just RightAssoc
      | T.isPrefixOf "Left" t || T.isPrefixOf "left" t = Just LeftAssoc
      | otherwise = Nothing

-- ── Helpers ───────────────────────────────────────────────────────

grabPos :: Parser SrcPos
grabPos = do
  sp <- getSourcePos
  pure $ SrcPos (sourceName sp) (unPos (sourceLine sp)) (unPos (sourceColumn sp))

pSep :: Parser ()
pSep = void (symbol ";") <|> void (some (lexeme newline))

skipBraceWhitespace :: Parser ()
skipBraceWhitespace = scn

-- ── Program ───────────────────────────────────────────────────────

pProgram :: Parser Expr
pProgram = do
  bss <- many (pTopBindings <* scn)
  pure $ Namespace (mergeAnnotations (concat bss))

-- | Merge annotation-only bindings (::, :~, :?) into subsequent value bindings
-- with the same name. In the unified architecture, annotations stay as separate
-- bindings in the Namespace — merging just groups them for the reducer.
mergeAnnotations :: [Binding] -> [Binding]
mergeAnnotations [] = []
mergeAnnotations [b] = [b]
mergeAnnotations (b1 : b2 : rest)
  | isAnnotationOnly b1 && bindName b1 == bindName b2 && not (isAnnotationOnly b2) =
    -- Keep both: the annotation binding stays, and the value binding follows
    b1 : mergeAnnotations (b2 : rest)
  | otherwise = b1 : mergeAnnotations (b2 : rest)
  where
    isAnnotationOnly b = bindDomain b `elem` [Type, Trait, Doc]

-- ── Top-level bindings ────────────────────────────────────────────

pTopBindings :: Parser [Binding]
pTopBindings = do
  _ <- L.indentGuard sc EQ pos1
  pBindingsAt pos1

pBindingsAt :: Pos -> Parser [Binding]
pBindingsAt ref = try (pure <$> pDomainBinding ref Type "::")
             <|> try (pure <$> pDomainBinding ref Trait ":~")
             <|> try (pure <$> pDomainBinding ref Doc ":?")
             <|> try (pParseDomainBinding ref)
             <|> try (pDestructBinding ref)
             <|> try pTupleDestruct
             <|> (pure <$> pValueBinding ref)

-- | Parse an annotation-domain binding: name :: expr, name :~ expr, name :? expr
-- In the unified architecture, these produce Binding with the appropriate domain tag.
pDomainBinding :: Pos -> Domain -> Text -> Parser Binding
pDomainBinding _ref dom op = do
  pos <- grabPos
  name <- pBindingName
  _ <- symbol op
  body <- pExpr
  pure $ Binding dom name [] body (Just pos)

-- | Parse :! (parse domain) — consumed by scanParseDecls, just skip here
pParseDomainBinding :: Pos -> Parser [Binding]
pParseDomainBinding _ref = do
  pos <- grabPos
  _ <- symbol "("
  op <- pOperator
  _ <- symbol ")"
  _ <- symbol ":!"
  body <- pExpr
  pure [Binding Parse op [] body (Just pos)]

-- | Parse a destructuring binding: {field1; field2} = expr
pDestructBinding :: Pos -> Parser [Binding]
pDestructBinding _ref = do
  pos <- grabPos
  off <- getOffset
  _ <- symbol "{"
  fields <- pDestructField `sepEndBy1` pSep
  _ <- symbol "}"
  _ <- symbol "="
  body <- pExpr
  let tmpName = T.pack ("_destruct_" ++ show off)
      tmpBind = Binding Value tmpName [] body (Just pos)
      fieldBinds = map (\(localName, fieldName) ->
        Binding Value localName [] (FieldAccess (Name tmpName) fieldName) (Just pos)
        ) fields
  pure (tmpBind : fieldBinds)

-- | Parse a tuple destructuring binding: (a, b) = expr
pTupleDestruct :: Parser [Binding]
pTupleDestruct = do
  pos <- grabPos
  off <- getOffset
  _ <- symbol "("
  names <- (scn *> (pIdentifier <|> symbol "_")) `sepEndBy1` (symbol "," <* scn)
  scn
  _ <- symbol ")"
  _ <- symbol "="
  body <- pExpr
  let tmpName = T.pack ("_destruct_" ++ show off)
  pure (Binding Value tmpName [] body (Just pos)
        : [ Binding Value n [] (FieldAccess (Name tmpName) (T.pack ('_' : show i))) (Just pos)
          | (i, n) <- zip [0 :: Int ..] names, n /= "_" ])

pDestructField :: Parser (Text, Text)
pDestructField = do
  skipBraceWhitespace
  name <- pDestructName
  mField <- optional (symbol "=" *> pDestructName)
  pure $ case mField of
    Just field -> (name, field)
    Nothing    -> (name, name)

-- | A name in a destructuring pattern: an identifier or a parenthesized
-- operator, as in {(>>); (<+>) = (+)} = import "ops".
pDestructName :: Parser Text
pDestructName = pIdentifier <|> try (symbol "(" *> pOperator <* symbol ")")

-- | Parse a value binding: name [params] = expr or name [params] := expr
pValueBinding :: Pos -> Parser Binding
pValueBinding ref = do
  pos <- grabPos
  name <- pBindingName
  params <- many (try pParam)
  -- Check for -> (match form)
  matchForm <- optional (try (symbol "->"))
  case matchForm of
    Just _ | not (null params) -> do
      let lastParam = last params
      inlineAlts <- try (pMatchAlt `sepBy1` symbol ";") <|> pure []
      let body = Case (Name lastParam) inlineAlts
      body' <- pIndentedChildren ref (Just body)
      pure $ Binding Value name params body' (Just pos)
    _ -> do
      dom <- pBindOp
      -- Nothing: no expression after `=` (the body comes from the block)
      mBody <- optional (try pExpr)
      mMatch <- optional (try pMatchArrow)
      let body' = case mMatch of
            Just alts -> Just (Case (fromMaybe (IntLit 0) mBody) alts)
            Nothing   -> mBody
      body'' <- pIndentedChildren ref body'
      pure $ Binding dom name params body'' (Just pos)

pBindOp :: Parser Domain
pBindOp = (Value <$ try (string "=" <* notFollowedBy (oneOf ("+-*/^<>=!&|@%?:" :: String)) <* sc))
      <|> (Lazy <$ symbol ":=")

isNamedBind :: Binding -> Bool
isNamedBind b = not ("_stmt_" `T.isPrefixOf` bindName b)

-- ── Indented children ─────────────────────────────────────────────

pIndentedChildren :: Pos -> Maybe Expr -> Parser Expr
pIndentedChildren ref mBody = case mBody of
  Just (Case scrut existingAlts) -> do
    alts <- many $ try $ do
      scn
      _ <- L.indentGuard sc GT ref
      pMatchAlt
    pure $ Case scrut (existingAlts ++ alts)
  _ -> do
    mBlock <- optional (try (symbol "=>"))
    children <- pIndentedStatements ref
    case mBlock of
      Just _ ->
        -- => operator: pass indented block as record argument
        pure $ App body (Record "" children)
      Nothing ->
        if null children then pure body
        else pure $ buildScope children mBody
  where body = fromMaybe (IntLit 0) mBody

-- | The statements of a block indented under column `ref`.  They all start
-- in the same column; a line indented further continues the statement
-- above it (a binding's local scope, or more of an expression).
pIndentedStatements :: Pos -> Parser [Binding]
pIndentedStatements ref = do
  mfirst <- optional $ try $ do
    scn
    col <- L.indentGuard sc GT ref
    (,) col <$> pStatementAt col
  case mfirst of
    Nothing -> pure []
    Just (col, first) -> do
      rest <- many $ try $ do
        scn
        _ <- L.indentGuard sc EQ col
        pStatementAt col
      -- a line indented past `ref` that doesn't line up with the block
      stray <- optional $ try $ lookAhead $ do
        scn
        cur <- L.indentLevel
        if cur > ref && cur /= col then pure cur else empty
      case stray of
        Just cur -> scn *> L.incorrectIndent EQ col cur
        Nothing -> pure (first ++ concat rest)

pStatementAt :: Pos -> Parser [Binding]
pStatementAt pos = try (pBindingsAt pos) <|> pBareExpr

pBareExpr :: Parser [Binding]
pBareExpr = do
  pos <- grabPos
  off <- getOffset
  ref <- L.indentLevel
  -- lines indented further than the statement continue it
  e <- withFold ref pExpr
  -- a match, as in a binding: x -> alternatives (inline, or indented below)
  mMatch <- optional (try pMatchArrow)
  mBlock <- if mMatch == Nothing then optional (try (symbol "=>")) else pure Nothing
  let name = T.pack ("_stmt_" ++ show off)
  case (mMatch, mBlock) of
    (Just alts, _) -> do
      body <- pIndentedChildren ref (Just (Case e alts))
      pure [Binding Value name [] body (Just pos)]
    (_, Just _) -> do
      children <- pIndentedStatements ref
      pure [Binding Value name [] (App e (Record "" children)) (Just pos)]
    _ ->
      pure [Binding Value name [] e (Just pos)]

-- | Combine a block of statements with the binding's body.  With no explicit
-- body, a trailing bare expression is the block's value; otherwise the named
-- bindings form an implicit record (or 0 if there are none).
buildScope :: [Binding] -> Maybe Expr -> Expr
buildScope children0 mBody =
  let (children, final) = rebindSequential children0
      latest n = Map.findWithDefault n n final
      body = case mBody of
        Just e -> renameAll final e
        Nothing
          | not (null children), not (isNamedBind (last children)) ->
            Name (bindName (last children))
          | otherwise ->
            -- (each name once, its last value: the block as a record)
            let named = Map.elems (Map.fromList [ (bindName b, (i, b)) | (i, b) <- zip [0 :: Int ..] children0, isNamedBind b ])
                -- Reference names from scope instead of duplicating expressions
                refs = [ b { bindBody = Name (latest (bindName b)) } | (_, b) <- sortOn fst named ]
            in if null named then IntLit 0 else Record "" refs
      (children', body') = rebindOuter children (Just body)
  in With (fromMaybe body body') children'

-- | A value (a binding without parameters that is not a function) defined
-- again in a block: the new one is in scope from there on, its own body
-- seeing the one before (acc = acc + 1), as each line follows the one
-- before. It gets a fresh name for the lines after it. (Functions are not:
-- a block's definitions of a function are one function, extended or
-- replaced: see Open Function Chaining.) The names each has at the end.
rebindSequential :: [Binding] -> ([Binding], Map.Map Text Text)
rebindSequential bs0 = let (bs, m, _) = foldl step ([], Map.empty, Map.empty) (zip [0 :: Int ..] bs0) in (reverse bs, m)
  where
    step (acc, m, seen) (i, b)
      | isValue b, isNamedBind b, bindName b /= "_", Map.member n seen =
          let fresh = "__outer" <> T.pack (show i) <> "_" <> n
          in (b' { bindName = fresh } : acc, Map.insert n fresh m, seen)
      | otherwise = (b' : acc, m, if isValue b then Map.insert n () seen else seen)
      where
        n = bindName b
        -- (a parameter of the same name is its own)
        b' = b { bindBody = renameAll (foldr Map.delete m (bindParams b)) (bindBody b) }
    isValue b = bindDomain b `elem` [Value, Lazy] && null (bindParams b) && case bindBody b of
      Lam _ _ -> False
      _ -> True

-- | renameName for each (old, new)
renameAll :: Map.Map Text Text -> Expr -> Expr
renameAll m e = Map.foldrWithKey renameName e m

-- | In a block, a binding without parameters that uses its own name outside
-- a lambda (x = x + 1, or {x = x} with a parameter x) means the outer
-- binding of that name. Such a binding gets a fresh name for the rest of
-- the block, so its own body sees the outer one. (A record built from the
-- block keeps the field name x.)
rebindOuter :: [Binding] -> Maybe Expr -> ([Binding], Maybe Expr)
rebindOuter children mBody = foldl step (children, mBody) (zip [0 :: Int ..] children)
  where
    step (bs, body) (i, b)
      | bindDomain b `elem` [Value, Lazy], null (bindParams b), isNamedBind b
      , let n = bindName b, refersDirectly n (bindBody b) =
          let fresh = "__outer" <> T.pack (show i) <> "_" <> n
              ren x = renameName n fresh x
              bs' = [ if j == i then c { bindName = fresh }
                      else if n `elem` bindParams c then c
                      else c { bindBody = ren (bindBody c) }
                    | (j, c) <- zip [0 :: Int ..] bs ]
          in (bs', fmap ren body)
      | otherwise = (bs, body)

-- | Whether an expression uses a name outside any lambda
refersDirectly :: Text -> Expr -> Bool
refersDirectly n e = case e of
  Name m -> m == n
  Lam _ _ -> False
  Thunk _ -> False
  With _ bs | any ((== n) . bindName) bs -> False
  Namespace bs | any ((== n) . bindName) bs -> False
  Quote _ -> False
  _ -> any (refersDirectly n) (exprChildren e)

-- | Rename the free uses of a name
renameName :: Text -> Text -> Expr -> Expr
renameName old new = go
  where
    go e = case e of
      Name m | m == old -> Name new
      BinOp o l r -> BinOp o (go l) (go r)
      App f x -> App (go f) (go x)
      Lam p b | p == old || lamParamName p == old -> e
              | otherwise -> Lam p (go b)
      Record t bs -> Record t (map field bs)
      FieldAccess x f -> FieldAccess (go x) f
      Namespace bs | binds bs -> e
                   | otherwise -> Namespace (map field bs)
      With b bs | binds bs -> e
                | otherwise -> With (go b) (map field bs)
      Case sc alts -> Case (go sc) [ if old `elem` patNames pat then a else Alt pat (fmap go g) (go body)
                                   | a@(Alt pat g body) <- alts ]
      Thunk x -> Thunk (go x)
      ListLit xs -> ListLit (map go xs)
      Quote x -> Quote x
      Splice x -> Splice (go x)
      _ -> e
    binds bs = any ((== old) . bindName) bs
    field b | old `elem` bindParams b = b
            | otherwise = b { bindBody = go (bindBody b) }
    patNames p = case p of
      PVar v -> [v]
      PRec _ fs -> concatMap (patNames . snd) fs
      PList ps r -> concatMap patNames ps ++ maybe [] pure r
      _ -> []

-- ── Match alternatives ────────────────────────────────────────────

pMatchArrow :: Parser [Alt]
pMatchArrow = do
  _ <- symbol "->"
  try (pMatchAlt `sepBy1` symbol ";") <|> pure []

pMatchAlt :: Parser Alt
pMatchAlt = try pGuardAlt <|> pPatternAlt

pGuardAlt :: Parser Alt
pGuardAlt = do
  col <- L.indentLevel
  _ <- symbol "|"
  cond <- pExpr
  _ <- symbol "="
  body <- pExpr >>= pAltMatch col
  let guard' = case cond of { Name "_" -> Nothing; _ -> Just cond }
  pure $ Alt PWild guard' body

pPatternAlt :: Parser Alt
pPatternAlt = do
  col <- L.indentLevel
  pat <- pPattern
  mGuard <- optional (try (symbol "|" *> pExpr))
  _ <- symbol "="
  body <- (pExpr >>= pAltMatch col) <|> pAltBlock col
  pure $ Alt pat mGuard body

-- | An alternative's body that is itself a match, as a binding's can be:
--   [x, ...xs] = b ->
--     [] = x
--     [y, ...ys] = x + y
-- (the inner alternatives inline after the arrow, or indented past the
-- alternative's column)
pAltMatch :: Pos -> Expr -> Parser Expr
pAltMatch col e = do
  mMatch <- optional (try pMatchArrow)
  case mMatch of
    Nothing -> pure e
    Just alts -> pIndentedChildren col (Just (Case e alts))

-- | An alternative's body as an indented block, when nothing follows its
-- `=` on the line:
--   Ok {value} =
--     n = len value
--     n * 2
pAltBlock :: Pos -> Parser Expr
pAltBlock col = do
  children <- pIndentedStatements col
  if null children then fail "expected an expression or an indented block" else pure (buildScope children Nothing)

-- ── Expressions ───────────────────────────────────────────────────

pExpr :: Parser Expr
pExpr = pInfix False

pExprML :: Parser Expr
pExprML = pInfix True

pInfix :: Bool -> Parser Expr
pInfix ml = pPrec ml 0

pPrec :: Bool -> Int -> Parser Expr
pPrec ml minPrec = do
  left <- pApp ml
  pInfixRest ml minPrec left

pInfixRest :: Bool -> Int -> Expr -> Parser Expr
pInfixRest ml minPrec left = do
  tbl <- asks peOps
  when ml (void scn)
  -- Try backtick infix
  mBacktick <- optional (try $ lookAhead pBacktickOp)
  case mBacktick of
    Just name -> do
      let (bPrec, bAssoc) = opInfoWith tbl name
      if bPrec < minPrec then pure left
      else do
        _ <- pBacktickOp
        if ml then scn else sc
        let nextPrec = if bAssoc == RightAssoc then bPrec else bPrec + 1
        right <- pPrec ml nextPrec
        pInfixRest ml minPrec (App (App (Name name) left) right)
    Nothing -> do
      mop <- optional (try $ lookAhead pOperator)
      case mop of
        Nothing -> pure left
        Just op ->
          let (prec, assoc) = opInfoWith tbl op
          in if prec < minPrec then pure left
             else do
               _ <- pOperator
               if ml then scn else sc
               let nextPrec = if assoc == RightAssoc then prec else prec + 1
               right <- pPrec ml nextPrec
               pInfixRest ml minPrec (BinOp op left right)

pBacktickOp :: Parser Text
pBacktickOp = try $ lexeme $ do
  _ <- char '`'
  name <- some (alphaNumChar <|> char '_' <|> char '\'')
  _ <- char '`'
  pure $ T.pack name

opInfoWith :: OpTable -> Text -> (Int, Assoc)
opInfoWith tbl op = case Map.lookup op tbl of
  Just info -> info
  Nothing   -> opInfo op

opInfo :: Text -> (Int, Assoc)
opInfo "<-" = (8,   LeftAssoc)
opInfo "|>" = (5,   LeftAssoc)
opInfo "||" = (15,  RightAssoc)
opInfo "&&" = (20,  RightAssoc)
opInfo ">>" = (10,  LeftAssoc)
opInfo "<<" = (10,  RightAssoc)
opInfo ":"  = (25,  RightAssoc)
opInfo "**" = (150, RightAssoc)
opInfo "*"  = (100, LeftAssoc)
opInfo "/"  = (100, LeftAssoc)
opInfo "%"  = (100, LeftAssoc)
opInfo "+"  = (50,  LeftAssoc)
opInfo "-"  = (50,  LeftAssoc)
opInfo "==" = (30,  LeftAssoc)
opInfo "/=" = (30,  LeftAssoc)
opInfo "<"  = (30,  LeftAssoc)
opInfo ">"  = (30,  LeftAssoc)
opInfo "<=" = (30,  LeftAssoc)
opInfo ">=" = (30,  LeftAssoc)
opInfo _    = (50,  LeftAssoc)

pOperator :: Parser Text
pOperator = try $ lexeme $ do
  op <- some (oneOf ("+-*/^<>=!&|@%?:" :: String))
  let t = T.pack op
  if t `elem` ["=", ":=", "->", "=>", "::", ":!", ":~", ":?"]
    then fail "reserved operator"
    else pure t

-- ── Application ───────────────────────────────────────────────────

pApp :: Bool -> Parser Expr
pApp ml = do
  when ml (void scn)
  f <- pAtomDot ml
  args <- many (try (pAppArg ml))
  pure $ foldl App f args

pAppArg :: Bool -> Parser Expr
pAppArg ml
  | ml = (scn *> pAtomDot ml) <|> pAtomDot ml
  | otherwise = pAtomDot ml

pAtomDot :: Bool -> Parser Expr
pAtomDot ml = do
  e <- pAtomML ml
  pDotChain e

pDotChain :: Expr -> Parser Expr
pDotChain e = do
  mDot <- optional (try (symbol "."))
  case mDot of
    Nothing -> pure e
    Just _  -> do
      field <- pAnyIdentifier
      pDotChain (FieldAccess e field)

-- ── Atoms ─────────────────────────────────────────────────────────

pAtomML :: Bool -> Parser Expr
pAtomML ml = choice
  [ pParens, pListLit, pThunk, pQuote, pSplice, pImport
  , try pStringLit, try pFloatLit, pIntLit
  , pLambdaML ml, try pUnionDecl, pScope, pNameOrRecord
  ]

-- | Parentheses hold data: () is the empty record, (a = 1; b = 2) a record
-- (its fields are computed in the enclosing scope, so they don't see each
-- other), (a, b) and (a,) tuples (records with fields _0, _1, ...), (+) an
-- operator, and (e) is e.
pParens :: Parser Expr
pParens = do
  _ <- symbol "("
  scn
  mop <- optional (try (pOperator <* scn <* symbol ")"))
  case mop of
    Just op -> pure $ Name op
    -- (the closing ")" without what follows it, taken after: a line after
    -- it, indented past the statement, continues the statement)
    Nothing -> (<* sc) $ noFold $ do
      emptyRec <- optional (char ')')
      case emptyRec of
        Just _ -> pure (Record "" [])
        Nothing -> do
          isRec <- startsField
          if isRec then Record "" <$> pRecordBody else do
            e <- pExprML
            scn
            mComma <- optional (symbol ",")
            case mComma of
              Just _ -> do
                scn
                rest <- pExprML `sepEndBy` (symbol "," *> scn)
                scn
                _ <- char ')'
                pure (tupleRecord (e : rest))
              Nothing -> do
                -- (e -> Pat = body; Pat = body): a match inside an
                -- expression; the alternatives may also go on separate lines
                mAlts <- optional (try pParenAlts)
                scn
                _ <- char ')'
                pure (maybe e (Case e) mAlts)

-- | Whether a record's first field comes next: `name params =` or `name :=`
startsField :: Parser Bool
startsField = fmap (maybe False (const True)) $ optional $ try $ lookAhead $ do
  _ <- pIdentifier
  _ <- many (try pIdentifier)
  void pBindOp

-- | The fields of a record after its opening parenthesis, and the `)`
-- (not what follows it)
pRecordBody :: Parser [Binding]
pRecordBody = do
  bs <- (skipBraceWhitespace *> pBraceBinding) `sepEndBy` pSep
  skipBraceWhitespace
  _ <- char ')'
  pure bs

-- | A tuple's record: fields _0, _1, ...
tupleRecord :: [Expr] -> Expr
tupleRecord es = Record "" [Binding Value (T.pack ('_' : show i)) [] e Nothing | (i, e) <- zip [0 :: Int ..] es]

-- | Inside ( ) line breaks are handled explicitly, so a statement's line
-- folding (continuation lines) is off: it would join an alternative's body
-- with the next alternative.
noFold :: Parser a -> Parser a
noFold = local (\e -> e { peFold = Nothing })

pParenAlts :: Parser [Alt]
pParenAlts = do
  _ <- symbol "->"
  scn
  first <- pMatchAlt
  rest <- many (try (scn *> optional (symbol ";") *> scn *> pMatchAlt))
  pure (first : rest)

pThunk :: Parser Expr
pThunk = symbol "~" *> (Thunk <$> pAtomDot False)

pQuote :: Parser Expr
pQuote = symbol "#" *> (Quote <$> pAtomDot False)

pSplice :: Parser Expr
pSplice = symbol "$" *> (Splice <$> pAtomDot False)

pImport :: Parser Expr
pImport = do
  _ <- try (lexeme (string "import") <* lookAhead (char '"'))
  _ <- char '"'
  s <- manyTill L.charLiteral (char '"')
  sc
  pure $ Import (T.pack s)

pListLit :: Parser Expr
pListLit = do
  _ <- symbol "["
  scn
  es <- pExprML `sepEndBy` (symbol "," *> scn)
  scn
  _ <- symbol "]"
  pure $ ListLit es

-- | Braces are a scope, the one-line form of an indented block: bindings
-- that see each other, bare expressions run in order, and the last bare
-- expression is the value; with none, the value is the record of the
-- bindings. {} is the empty record.
pScope :: Parser Expr
pScope = do
  _ <- symbol "{"
  bs <- pBraceBindings
  _ <- symbol "}"
  pure $ if null bs then Record "" []
         else if independent bs then Record "" bs
         else buildScope bs Nothing

-- | Bindings none of which uses another: as a scope without a final
-- expression they mean the same as a record of them, and are built as one
independent :: [Binding] -> Bool
independent bs =
  all (\b -> isNamedBind b && bindDomain b == Value) bs
  && not (any (\b -> any (\o -> bindName o /= bindName b && mentions (bindName o) (bindBody b)) bs) bs)
  where
    mentions n e = case e of
      Name m -> m == n
      _ -> any (mentions n) (exprChildren e)

pUnionDecl :: Parser Expr
pUnionDecl = do
  _ <- symbol "{"
  skipBraceWhitespace
  ctors <- pConstructorDecl `sepEndBy1` pSep
  skipBraceWhitespace
  _ <- symbol "}"
  pure $ Namespace (map ctorToBinding ctors)

pConstructorDecl :: Parser (Text, [Text])
pConstructorDecl = do
  skipBraceWhitespace
  name <- pAnyIdentifier
  if T.null name || not (isUpper (T.head name))
    then fail "expected uppercase constructor name"
    else do
      fields <- many pConstructorField
      let named = zipWith (\f i -> if f == "_" then T.pack ("_" ++ show i) else f)
                          fields [0::Int ..]
      pure (name, named)

pConstructorField :: Parser Text
pConstructorField = symbol "_" <|> lexeme (do
  c <- lowerChar
  cs <- many (alphaNumChar <|> char '_' <|> char '\'')
  pure $ T.pack (c : cs))

ctorToBinding :: (Text, [Text]) -> Binding
ctorToBinding (name, []) = Binding Value name [] (Record name []) Nothing
ctorToBinding (name, params) =
  let fields = [Binding Value p [] (Name p) Nothing | p <- params]
      body = foldr Lam (Record name fields) params
  in Binding Value name [] body Nothing

pBraceBindings :: Parser [Binding]
pBraceBindings = do
  bs <- concat <$> (pBraceBindingOrDestruct `sepEndBy` pSep)
  skipBraceWhitespace
  pure bs

pBraceBindingOrDestruct :: Parser [Binding]
pBraceBindingOrDestruct = try pBraceDestruct <|> try (skipBraceWhitespace *> pTupleDestruct) <|> try (pure <$> pBraceBinding) <|> try pBraceBareExpr

pBraceBareExpr :: Parser [Binding]
pBraceBareExpr = do
  skipBraceWhitespace
  pos <- grabPos
  off <- getOffset
  e <- pExpr
  let name = T.pack ("_stmt_" ++ show off)
  pure [Binding Value name [] e (Just pos)]

pBraceDestruct :: Parser [Binding]
pBraceDestruct = do
  skipBraceWhitespace
  pos <- grabPos
  off <- getOffset
  _ <- symbol "{"
  fields <- pDestructField `sepEndBy1` pSep
  _ <- symbol "}"
  _ <- symbol "="
  body <- pExpr
  let tmpName = T.pack ("_destruct_" ++ show off)
      tmpBind = Binding Value tmpName [] body (Just pos)
      fieldBinds = map (\(localName, fieldName) ->
        Binding Value localName [] (FieldAccess (Name tmpName) fieldName) (Just pos)
        ) fields
  pure (tmpBind : fieldBinds)

pBraceBinding :: Parser Binding
pBraceBinding = do
  skipBraceWhitespace
  pos <- grabPos
  ref <- L.indentLevel
  name <- pIdentifier
  -- Reject positional field names
  case T.uncons name of
    Just ('_', rest) | not (T.null rest) && T.all isDigit rest ->
      fail $ "'" ++ T.unpack name ++ "' is reserved for positional field access"
    _ -> pure ()
  params <- many (try pIdentifier)
  dom <- pBindOp
  body <- pExpr
  mMatch <- optional (try pMatchArrow)
  let body'' = case mMatch of
        Just alts -> Case body alts
        Nothing   -> body
  body''' <- case body'' of
    Case scrut existingAlts -> do
      alts <- many $ try $ do
        scn
        _ <- L.indentGuard sc GT ref
        pMatchAlt
      pure $ Case scrut (existingAlts ++ alts)
    _ -> do
      mBlock <- optional (try (symbol "=>"))
      children <- pIndentedStatements ref
      case mBlock of
        Just _ ->
          -- => operator: pass indented block as record argument
          pure $ App body'' (Record "" children)
        Nothing ->
          if null children then pure body''
          else pure $ buildScope children (Just body'')
  pure $ Binding dom name params body''' (Just pos)

pStringLit :: Parser Expr
pStringLit = lexeme $ try pTripleString <|> pSingleString

pTripleString :: Parser Expr
pTripleString = do
  _ <- string "\"\"\""
  _ <- optional (char '\n')
  content <- manyTill anySingle (string "\"\"\"")
  let ls = T.splitOn "\n" (T.pack content)
      -- Last line is the indentation before closing """; use it for margin, then remove
      -- (unless there is text before the """: then it is a line of the string)
      (contentLines, closingLine) = case ls of
        [] -> ([], "")
        xs | T.all (== ' ') (last xs) -> (init xs, last xs)
           | otherwise -> (xs, "")
      -- Margin from closing line indentation (or minimum of non-empty lines)
      closingMargin = case ls of
        xs@(_ : _) | not (T.all (== ' ') (last xs)) -> maxBound
        _ -> T.length (T.takeWhile (== ' ') closingLine)
      nonEmpty = filter (not . T.null . T.stripStart) contentLines
      margin = case nonEmpty of
        [] -> if closingMargin == maxBound then 0 else closingMargin
        _  -> min closingMargin (minimum (map (T.length . T.takeWhile (== ' ')) nonEmpty))
      stripped = map (T.drop margin) contentLines
      -- Remove trailing empty lines
      trimmed = reverse $ dropWhile T.null $ reverse stripped
  pure $ StringLit (T.intercalate "\n" trimmed)

pSingleString :: Parser Expr
pSingleString = do
  _ <- char '"'
  s <- manyTill L.charLiteral (char '"')
  pure $ StringLit (T.pack s)

pIntLit :: Parser Expr
pIntLit = IntLit <$> lexeme (L.signed (pure ()) decimal)

pFloatLit :: Parser Expr
pFloatLit = FloatLit <$> lexeme (L.signed (pure ()) float)

pLambdaML :: Bool -> Parser Expr
pLambdaML ml = do
  _ <- symbol "\\"
  params <- some pParam
  _ <- symbol "->"
  body <- if ml then pExprML else pExpr
  pure $ foldr Lam body params

-- | A name; an uppercase name followed by a parenthesised record is a
-- tagged record: Point (x = 1; y = 2), Empty ()
pNameOrRecord :: Parser Expr
pNameOrRecord = do
  n <- pAnyIdentifier
  if not (T.null n) && isUpper (T.head n)
    then do
      mbs <- optional $ try $ do
        _ <- symbol "("
        scn
        ([] <$ symbol ")") <|> (startsField >>= \ok -> if ok then pRecordBody <* sc else empty)
      case mbs of
        Just bs -> pure $ Record n bs
        Nothing -> pure $ Name n
    else pure $ Name n

-- ── Identifiers ───────────────────────────────────────────────────

pIdentifier :: Parser Text
pIdentifier = try $ lexeme $ do
  c <- lowerChar <|> char '_'
  cs <- many (alphaNumChar <|> char '_' <|> char '\'')
  pure $ T.pack (c : cs)

pAnyIdentifier :: Parser Text
pAnyIdentifier = lexeme $ do
  c <- letterChar <|> char '_'
  cs <- many (alphaNumChar <|> char '_' <|> char '\'')
  pure $ T.pack (c : cs)

pParam :: Parser Text
pParam = try pQuotedParam <|> pIdentifier

pQuotedParam :: Parser Text
pQuotedParam = try $ lexeme $ do
  _ <- char '#'
  c <- lowerChar <|> char '_'
  cs <- many (alphaNumChar <|> char '_' <|> char '\'')
  pure $ T.pack ('#' : c : cs)

-- ── Binding names ─────────────────────────────────────────────────

pBindingName :: Parser Text
pBindingName = try pOpBindingName <|> try pRegularBindingName

pOpBindingName :: Parser Text
pOpBindingName = try $ do
  _ <- symbol "("
  op <- pOperator
  _ <- symbol ")"
  _ <- lookAhead (try pIdentifier <|> try (symbol "::" *> pure "")
              <|> try (symbol ":~" *> pure "") <|> try (symbol ":?" *> pure "")
              <|> try (symbol "=" *> pure "") <|> try (symbol ":=" *> pure ""))
  pure op

pRegularBindingName :: Parser Text
pRegularBindingName = try $ do
  n <- pAnyIdentifier
  case T.uncons n of
    Just ('_', rest) | not (T.null rest) && T.all isDigit rest ->
      fail $ "'" ++ T.unpack n ++ "' is reserved for positional field access"
    _ -> pure ()
  if not (T.null n) && isUpper (T.head n)
    then do
      _ <- lookAhead (try (symbol "=" *> symbol "{")
                  <|> try (symbol "=" *> symbol "(" *> pure "(")
                  <|> try (symbol "=" *> pAnyIdentifier *> symbol "{" *> pure "{")
                  <|> try (symbol "=" *> pAnyIdentifier *> pure "")
                  <|> try (symbol "::" *> pure "")
                  <|> try (symbol ":~" *> pure "")
                  <|> try (symbol ":?" *> pure ""))
      pure n
    else pure n

-- ── Patterns ──────────────────────────────────────────────────────

pPattern :: Parser Pat
pPattern = choice
  [ pPatTuple, pPatRecord, pPatBareRecord, pPatConstructor, pPatList
  , pPatLitInt, pPatLitStr, pPatWild, pPatVar
  ]

pPatAtom :: Parser Pat
pPatAtom = choice
  [ pPatTuple, pPatRecord, pPatBareRecord, pPatList, pPatLitInt, pPatLitStr, pPatWild
  , try (between (symbol "(") (symbol ")") pPattern)
  , pPatVar
  ]

pPatRecord :: Parser Pat
pPatRecord = try $ do
  tag <- pAnyIdentifier
  if not (T.null tag) && isUpper (T.head tag)
    then do
      _ <- symbol "{"
      fields <- pPatField `sepEndBy` pSep
      _ <- symbol "}"
      pure $ PRec tag fields
    else fail "expected uppercase tag"

-- | A record pattern without a tag, matching a record with no tag by its
-- fields: {status = 0; stdout}, as in Ok {value = {status = 0; stdout}}
pPatBareRecord :: Parser Pat
pPatBareRecord = try $ do
  _ <- symbol "{"
  fields <- pPatField `sepEndBy` pSep
  _ <- symbol "}"
  pure $ PRec "" fields

-- | A tuple pattern: (p, q), (p,)
pPatTuple :: Parser Pat
pPatTuple = try $ do
  _ <- symbol "("
  first <- pPattern
  _ <- symbol ","
  rest <- pPattern `sepEndBy` symbol ","
  _ <- symbol ")"
  pure $ PRec "" (zip [T.pack ('_' : show i) | i <- [0 :: Int ..]] (first : rest))

pPatList :: Parser Pat
pPatList = try $ do
  _ <- symbol "["
  (pats, mrest) <- pPatListElements
  _ <- symbol "]"
  pure $ PList pats mrest

pPatListElements :: Parser ([Pat], Maybe Text)
pPatListElements = do
  mEnd <- optional (lookAhead (symbol "]"))
  case mEnd of
    Just _ -> pure ([], Nothing)
    Nothing -> do
      mSpread <- optional (try (symbol "..." *> pIdentifier))
      case mSpread of
        Just rest -> pure ([], Just rest)
        Nothing -> do
          p <- pPattern
          mComma <- optional (symbol ",")
          case mComma of
            Nothing -> pure ([p], Nothing)
            Just _ -> do
              (rest, mrestName) <- pPatListElements
              pure (p : rest, mrestName)

pPatField :: Parser (Text, Pat)
pPatField = do
  skipBraceWhitespace
  name <- pIdentifier
  mpat <- optional (symbol "=" *> pPattern)
  pure $ case mpat of
    Just p  -> (name, p)
    Nothing -> (name, PVar name)

-- (an integer or a float: 2 matches integers, 2.0 floats)
pPatLitInt :: Parser Pat
pPatLitInt = try (PLit . FloatLit <$> lexeme (L.signed (pure ()) float))
         <|> PLit . IntLit <$> lexeme (L.signed (pure ()) decimal)

pPatLitStr :: Parser Pat
pPatLitStr = PLit <$> pStringLit

pPatWild :: Parser Pat
pPatWild = PWild <$ symbol "_"

pPatVar :: Parser Pat
pPatVar = PVar <$> pIdentifier

pPatConstructor :: Parser Pat
pPatConstructor = try $ do
  tag <- pAnyIdentifier
  if not (T.null tag) && isUpper (T.head tag)
    then do
      args <- many (try pPatAtom)
      let fields = zipWith (\i p -> (T.pack ("_" ++ show i), p)) [(0::Int)..] args
      pure $ PRec tag fields
    else fail "expected uppercase constructor"
