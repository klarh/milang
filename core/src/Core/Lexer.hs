{-# LANGUAGE OverloadedStrings #-}
module Core.Lexer
  ( Parser, Assoc(..), OpTable
  , decimal, float
  , PEnv(..), withFold
  , sc, scn
  , lexeme, lexemeN
  , symbol, symbolN
  , identifier, upperIdentifier
  , operator
  , intLiteral, floatLiteral, stringLiteral
  ) where

import Data.Void (Void)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import Control.Monad (void)
import Control.Monad.Reader (Reader, asks, local)
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L

data Assoc = LeftAssoc | RightAssoc deriving (Eq, Show)
type OpTable = Map.Map Text (Int, Assoc)

-- | The parser's environment: the operator table, and the fold column.
-- While a fold column is set, an expression continues onto following lines
-- indented past it (see 'withFold').
data PEnv = PEnv { peOps :: OpTable, peFold :: Maybe Pos }

type Parser = ParsecT Void Text (Reader PEnv)

-- | Parse with line folding: a line indented further than the given column
-- continues the current line (like a `\` at the end of the line).
withFold :: Pos -> Parser a -> Parser a
withFold col = local (\e -> e { peFold = Just col })

-- | A newline (and any blank or comment-only lines) before a line indented
-- past the fold column.
foldedNewline :: Parser ()
foldedNewline = do
  mcol <- asks peFold
  case mcol of
    Nothing -> empty
    Just col -> try $ do
      _ <- newline
      L.space space1 lineComment blockComment
      cur <- L.indentLevel
      if cur > col then pure () else empty

-- | Line comment
lineComment :: Parser ()
lineComment = L.skipLineComment "--"

-- | Nestable block comment
blockComment :: Parser ()
blockComment = L.skipBlockCommentNested "/*" "*/"

-- | Inline block comment (no newlines inside)
inlineBlockComment :: Parser ()
inlineBlockComment = try $ do
  _ <- string "/*"
  _ <- manyTill (satisfy (/= '\n')) (string "*/")
  pure ()

-- | Line continuation: backslash at end of line
lineContinuation :: Parser ()
lineContinuation = try $ do
  _ <- char '\\'
  _ <- many (char ' ' <|> char '\t')
  _ <- newline
  pure ()

-- | Space consumer: spaces/tabs only (preserves newlines for indentation)
sc :: Parser ()
sc = L.space
  (void (some (char ' ' <|> char '\t')) <|> lineContinuation <|> foldedNewline)
  lineComment
  inlineBlockComment

-- | Space consumer that also eats newlines (for inside delimiters)
scn :: Parser ()
scn = L.space space1 lineComment blockComment

-- | Wrap parser to consume trailing same-line whitespace
lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

-- | Wrap parser to consume trailing whitespace including newlines
lexemeN :: Parser a -> Parser a
lexemeN = L.lexeme scn

-- | Parse exact string, consume same-line whitespace
symbol :: Text -> Parser Text
symbol = L.symbol sc

-- | Parse exact string, consume whitespace including newlines
symbolN :: Text -> Parser Text
symbolN = L.symbol scn

-- | Lowercase identifier
identifier :: Parser Text
identifier = lexeme $ do
  c <- lowerChar <|> char '_'
  cs <- many (alphaNumChar <|> char '_' <|> char '\'')
  pure $ T.pack (c : cs)

-- | Uppercase identifier (record tags, constructors)
upperIdentifier :: Parser Text
upperIdentifier = lexeme $ do
  c <- upperChar
  cs <- many (alphaNumChar <|> char '_' <|> char '\'')
  pure $ T.pack (c : cs)

-- | Operator: sequence of operator characters
operator :: Parser Text
operator = lexeme $ do
  op <- some (oneOf ("+-*/^<>=!&|@%~?." :: String))
  pure $ T.pack op

-- | Integer literal
intLiteral :: Parser Integer
intLiteral = lexeme decimal

-- | Float literal
floatLiteral :: Parser Double
floatLiteral = lexeme float

-- | Digits as an Integer. (Not L.decimal: megaparsec 9's number lexers
-- build their result through Word, which on wasm32 has 32 bits, and give
-- wrong numbers there.)
decimal :: Parser Integer
decimal = foldl (\a c -> a * 10 + toInteger (fromEnum c - fromEnum '0')) 0 <$> some digitChar <?> "integer"

-- | A float as L.float reads one: digits, then a fraction, an exponent or
-- both (1.5, 1.5e3, 1e3), as the nearest Double
float :: Parser Double
float = (do
  ds <- some digitChar
  frac <- optional (try (char '.' *> some digitChar))
  ex <- optional (try expo)
  case (frac, ex) of
    (Nothing, Nothing) -> fail "a float needs a fraction or an exponent"
    _ -> pure (read (ds ++ "." ++ maybe "0" id frac ++ maybe "" ('e' :) ex))) <?> "floating point number"
  where
    expo = do
      _ <- char' 'e'
      sign <- optional (oneOf ("+-" :: String))
      e <- some digitChar
      pure (maybe "" (\c -> if c == '-' then "-" else "") sign ++ e)

-- | String literal with escape sequences
stringLiteral :: Parser Text
stringLiteral = lexeme $ do
  _ <- char '"'
  s <- manyTill L.charLiteral (char '"')
  pure $ T.pack s
