{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | milang lsp: a language server over stdin/stdout.
--
-- * diagnostics: the errors and warnings `milang run` would report, for the
--   text in the editor (checked a moment after typing stops);
-- * formatting: 'formatSource' (whitespace only, as `milang fmt`);
-- * hover: a binding's head, annotations and documentation (as
--   `milang doc` shows them), or the standard library reference entry;
-- * go to definition: bindings in the file, in the blocks around the
--   cursor, and in imported modules (@m.name@);
-- * document symbols: the bindings, nested as the blocks are.
--
-- The compiler pipeline comes in as a 'Checker' (it lives in Main).
module Core.LSP (Checker(..), runLsp) where

import Control.Concurrent
import Control.Exception
import Control.Monad (forever, when)
import qualified Data.Aeson as A
import Data.Aeson (Value(..), object, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlpha, isAlphaNum, isAscii, isDigit, isUpper, ord)
import Data.IORef
import Data.List (sortOn, maximumBy)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import Data.Text (Text)
import Data.Void (Void)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import Numeric (showHex)
import System.Directory (makeAbsolute)
import System.Exit (exitWith, ExitCode(..))
import System.FilePath (isAbsolute, takeDirectory, (</>), normalise)
import System.IO
import System.Info (os)
import System.Timeout (timeout)
import Text.Megaparsec (ParseErrorBundle(..), errorOffset, parseErrorTextPretty)

import Core.Syntax hiding (Doc)
import Core.Parser (parseProgram)
import Core.Format (formatSource, sameProgram)
import Core.Doc (bindingDoc)

-- | The compiler, as the server uses it.
data Checker = Checker
  { ckResolve   :: FilePath -> Text -> Expr -> IO (Either String Expr)
    -- ^ resolve a parsed program's imports (the file, its text)
  , ckCheck     :: FilePath -> Expr -> ([(Maybe SrcPos, String)], [(Maybe SrcPos, String)])
    -- ^ errors and warnings of a resolved program
  , ckPrelude   :: (Text, [Binding])   -- ^ the prelude's source and bindings
  , ckStdlibDoc :: Text                -- ^ the standard library reference (Markdown)
  , ckExplain   :: IO [(Text, Text)]
    -- ^ what compile time went to in the checks since it was last asked:
    -- a hint for each binding worth one
  }

data Doc = Doc
  { dText     :: !Text
  , dVersion  :: !Int
  , dResolved :: !(Maybe Expr)        -- ^ from the last check whose imports resolved
  , dWorker   :: !(Maybe ThreadId)
  , dHints    :: ![(Text, Text)]      -- ^ the last check's compile-time hints, by binding
  }

data Server = Server
  { svOut      :: MVar Handle
  , svDocs     :: MVar (Map.Map Text Doc)
  , svChecker  :: Checker
  , svShutdown :: IORef Bool
  , svStdlib   :: Map.Map Text (Text, Text)   -- ^ name -> (type, description)
  }

runLsp :: Checker -> IO ()
runLsp ck = do
  -- the protocol has stdout to itself: anything else printed goes to stderr
  out <- hDuplicate stdout
  hDuplicateTo stderr stdout
  hSetBinaryMode out True
  hSetBinaryMode stdin True
  hSetBuffering stdin (BlockBuffering Nothing)
  outVar <- newMVar out
  docs <- newMVar Map.empty
  down <- newIORef False
  let srv = Server outVar docs ck down (stdlibTable (ckStdlibDoc ck))
  forever $ do
    msg <- readMessage stdin
    case msg of
      Nothing -> exitWith (ExitFailure 1)          -- (the client went away)
      Just Nothing -> pure ()                       -- (not JSON: ignored)
      Just (Just v) -> dispatch srv v `catch` \(e :: SomeException) ->
        case fromException e of
          Just (ec :: ExitCode) -> throwIO ec
          Nothing -> do
            hPutStrLn stderr ("milang lsp: " ++ show e)
            case field "id" v of
              Just i -> sendError srv i (-32603) (T.pack (show e))
              Nothing -> pure ()

-- ── Messages ────────────────────────────────────────────────────────

-- | Nothing at the end of input; Just Nothing for a body that is not JSON.
readMessage :: Handle -> IO (Maybe (Maybe Value))
readMessage h = headers Nothing
  where
    headers len = do
      eof <- hIsEOF h
      if eof then pure Nothing else do
        l <- BC.filter (/= '\r') <$> BC.hGetLine h
        if B.null l
          then case len of
            Just n -> Just . A.decodeStrict <$> B.hGet h n
            Nothing -> headers Nothing
          else case BC.stripPrefix "Content-Length:" l of
            Just rest | Just (n, _) <- BC.readInt (BC.dropWhile (== ' ') rest) -> headers (Just n)
            _ -> headers len

send :: Server -> Value -> IO ()
send srv v = withMVar (svOut srv) $ \h -> do
  let body = A.encode v
  B.hPut h (BC.pack ("Content-Length: " ++ show (BL.length body) ++ "\r\n\r\n"))
  BL.hPut h body
  hFlush h

respond :: Server -> Value -> Value -> IO ()
respond srv i result = send srv (object ["jsonrpc" .= ("2.0" :: Text), "id" .= i, "result" .= result])

sendError :: Server -> Value -> Int -> Text -> IO ()
sendError srv i code msg = send srv $ object
  [ "jsonrpc" .= ("2.0" :: Text), "id" .= i
  , "error" .= object ["code" .= code, "message" .= msg] ]

notify :: Server -> Text -> Value -> IO ()
notify srv method params = send srv (object ["jsonrpc" .= ("2.0" :: Text), "method" .= method, "params" .= params])

field :: Text -> Value -> Maybe Value
field k (Object o) = KM.lookup (K.fromText k) o
field _ _ = Nothing

path' :: [Text] -> Value -> Maybe Value
path' ks v = foldl (\acc k -> acc >>= field k) (Just v) ks

textAt :: [Text] -> Value -> Maybe Text
textAt ks v = case path' ks v of
  Just (String t) -> Just t
  _ -> Nothing

intAt :: [Text] -> Value -> Maybe Int
intAt ks v = case path' ks v of
  Just n -> case A.fromJSON n of
    A.Success i -> Just i
    _ -> Nothing
  _ -> Nothing

dispatch :: Server -> Value -> IO ()
dispatch srv v = do
  let method = fromMaybe "" (textAt ["method"] v)
      mid = field "id" v
      params = fromMaybe Null (field "params" v)
      uri = fromMaybe "" (textAt ["textDocument", "uri"] params)
      reply r = maybe (pure ()) (\i -> respond srv i r) mid
  down <- readIORef (svShutdown srv)
  case method of
    "initialize" -> reply $ object
      [ "capabilities" .= object
          [ "textDocumentSync" .= object
              [ "openClose" .= True, "change" .= (1 :: Int)
              , "save" .= object ["includeText" .= True] ]
          , "hoverProvider" .= True
          , "definitionProvider" .= True
          , "documentSymbolProvider" .= True
          , "documentFormattingProvider" .= True
          , "inlayHintProvider" .= True ]
      , "serverInfo" .= object ["name" .= ("milang" :: Text)] ]
    "shutdown" -> writeIORef (svShutdown srv) True >> reply Null
    "exit" -> exitWith (if down then ExitSuccess else ExitFailure 1)
    "textDocument/didOpen" -> do
      let text = fromMaybe "" (textAt ["textDocument", "text"] params)
          ver = fromMaybe 0 (intAt ["textDocument", "version"] params)
      modifyMVar_ (svDocs srv) $ \m ->
        pure (Map.insert uri (Doc text ver Nothing Nothing []) m)
      schedule srv uri
    "textDocument/didChange" -> do
      let ver = intAt ["textDocument", "version"] params
          changes = case path' ["contentChanges"] params of
            Just (Array a) -> foldr (:) [] a
            _ -> []
      case reverse [t | c <- changes, Just t <- [textAt ["text"] c]] of
        (text : _) -> do
          modifyMVar_ (svDocs srv) $ \m -> pure $ Map.adjust
            (\d -> d { dText = text, dVersion = fromMaybe (dVersion d + 1) ver }) uri m
          schedule srv uri
        [] -> pure ()
    "textDocument/didSave" -> do
      case textAt ["text"] params of
        Just text -> modifyMVar_ (svDocs srv) $ \m -> pure $ Map.adjust
          (\d -> if dText d == text then d else d { dText = text, dVersion = dVersion d + 1 }) uri m
        Nothing -> pure ()
      schedule srv uri
    "textDocument/didClose" -> do
      old <- modifyMVar (svDocs srv) $ \m -> pure (Map.delete uri m, Map.lookup uri m)
      mapM_ killThread (old >>= dWorker)
      notify srv "textDocument/publishDiagnostics" $
        object ["uri" .= uri, "diagnostics" .= ([] :: [Value])]
    "textDocument/formatting" -> withDoc uri reply $ \d -> reply (formatEdits (uriToPath uri) (dText d))
    "textDocument/documentSymbol" -> withDoc uri reply $ \d ->
      reply $ case parseProgram (uriToPath uri) (dText d) of
        Right (Namespace bs) -> toJSONList (symbols (dText d) (length (T.lines (dText d))) bs)
        _ -> Null
    "textDocument/hover" -> withDoc uri reply $ \d -> do
      r <- hover srv uri d (position params)
      reply (fromMaybe Null r)
    "textDocument/definition" -> withDoc uri reply $ \d -> do
      r <- definition srv uri d (position params)
      reply (fromMaybe Null r)
    "textDocument/inlayHint" -> withDoc uri reply $ \d -> reply (toJSONList (inlayHints uri d))
    _ -> case mid of
      Just i | not ("$/" `T.isPrefixOf` method) -> sendError srv i (-32601) ("unknown method: " <> method)
      _ -> pure ()
  where
    withDoc uri reply k = do
      m <- readMVar (svDocs srv)
      maybe (reply Null) k (Map.lookup uri m)
    position params = (fromMaybe 0 (intAt ["position", "line"] params), fromMaybe 0 (intAt ["position", "character"] params))

toJSONList :: [Value] -> Value
toJSONList = A.toJSON

-- ── Diagnostics ─────────────────────────────────────────────────────

-- | Check a document a moment after its last change (a newer change
-- cancels the check), and publish what it found.
schedule :: Server -> Text -> IO ()
schedule srv uri = modifyMVar_ (svDocs srv) $ \m -> case Map.lookup uri m of
  Nothing -> pure m
  Just d -> do
    mapM_ killThread (dWorker d)
    t <- forkIO (threadDelay 250000 >> check srv uri (dText d) (dVersion d))
    pure (Map.insert uri d { dWorker = Just t } m)

check :: Server -> Text -> Text -> Int -> IO ()
check srv uri text ver = do
  let file = uriToPath uri
      ck = svChecker srv
  r <- timeout (30 * 1000000) $ case parseProgram file text of
    Left bundle -> pure (parseDiags text bundle, Nothing)
    Right ast -> do
      res <- tryNonAsync (ckResolve ck file text ast >>= \x -> evaluate (either length (const 0) x) >> pure x)
      case res of
        Left e -> pure ([diag text 1 Nothing (Left 0) ("internal error: " ++ show e)], Nothing)
        Right (Left msg) -> pure ([diag text 1 Nothing (Left 0) msg], Nothing)
        Right (Right resolved) -> do
          out <- tryNonAsync $ do
            _ <- ckExplain ck
            let (es, ws) = ckCheck ck file resolved
            _ <- evaluate (length (show (es, ws)))
            hs <- ckExplain ck
            pure (es, ws, hs)
          pure $ case out of
            Left e -> ([diag text 1 Nothing (Left 0) ("internal error: " ++ show e)], Just (resolved, []))
            Right (es, ws, hs) ->
              ( concat ([located file text 1 p m | (p, m) <- es] ++ [located file text 2 p m | (p, m) <- ws])
              , Just (resolved, hs) )
  let (diags, checked) = fromMaybe
        ([diag text 2 Nothing (Left 0) "milang lsp: checking took more than 30 s; stopped"], Nothing) r
      resolved = fst <$> checked
  current <- modifyMVar (svDocs srv) $ \m -> case Map.lookup uri m of
    Just d | dVersion d == ver ->
      pure (Map.insert uri d { dResolved = maybe (dResolved d) Just resolved, dWorker = Nothing
                             , dHints = maybe (dHints d) snd checked } m, True)
    _ -> pure (m, False)
  when current $ notify srv "textDocument/publishDiagnostics" $
    object ["uri" .= uri, "version" .= ver, "diagnostics" .= diags]

-- | Hints at the end of a binding's first line: what its compile time went
-- to (see ckExplain), for this file's top-level bindings
inlayHints :: Text -> Doc -> [Value]
inlayHints uri d = case dResolved d of
  Just (Namespace bs) ->
    [ object [ "position" .= object ["line" .= (l - 1), "character" .= lineLen (l - 1)]
             , "label" .= ("⏱ " <> h), "paddingLeft" .= True ]
    | b <- bs, Just p <- [bindPos b], normalise (srcFile p) == normalise file
    , Just h <- [lookup (bindName b) (dHints d)], let l = srcLine p ]
  _ -> []
  where
    file = uriToPath uri
    ls = T.lines (dText d)
    lineLen i = if i < length ls then T.length (ls !! i) else 0

tryNonAsync :: IO a -> IO (Either SomeException a)
tryNonAsync act = (Right <$> act) `catch` \e -> case fromException e of
  Just (_ :: SomeAsyncException) -> throwIO e
  Nothing -> pure (Left e)

parseDiags :: Text -> ParseErrorBundle Text Void -> [Value]
parseDiags text bundle =
  [ diag text 1 Nothing (Left (errorOffset e)) (strip (parseErrorTextPretty e))
  | e <- NE.toList (bundleErrors bundle) ]
  where strip = T.unpack . T.strip . T.pack

-- | Diagnostics at a source position: in this file, at the name there;
-- elsewhere (an imported module, or no position), at the top of this file
-- with the position in the message. (Messages for one line come joined
-- with "; ", and an undefined name is marked where it is used, after the
-- binding the compiler reports it at.)
located :: FilePath -> Text -> Int -> Maybe SrcPos -> String -> [Value]
located file text sev mpos msg = map one (splitMsgs msg)
  where
    one m = case mpos of
      Just p | sameFile (srcFile p) file ->
        let at = fromMaybe (srcLine p, srcCol p) (undefinedName m >>= useAfter (srcLine p, srcCol p))
        in diag text sev Nothing (Right at) m
      Just p -> diag text sev Nothing (Left 0) (prettySrcPos p ++ ": " ++ m)
      Nothing -> diag text sev Nothing (Left 0) m
    splitMsgs m = map T.unpack (T.splitOn "; " (T.pack m))
    undefinedName m = case T.breakOn "undefined name: " (T.pack m) of
      (_, rest) | not (T.null rest) ->
        let n = T.takeWhile identChar (T.drop (T.length "undefined name: ") rest)
        in if T.null n then Nothing else Just n
      _ -> Nothing
    -- the first use of a name at or after a (line, column), as one
    useAfter (l0, c0) n = listToMaybe
      [ (l, columnOf lineT i)
      | (l, lineT) <- take 400 (drop (l0 - 1) (zip [1 ..] (T.splitOn "\n" text)))
      , i <- wordStarts n lineT
      , l > l0 || columnOf lineT i >= c0 ]
    wordStarts n lineT =
      [ i | (before, _) <- T.breakOnAll n lineT
          , let i = T.length before
          , i == 0 || not (identChar (T.index lineT (i - 1)) || T.index lineT (i - 1) == '.')
          , i + T.length n >= T.length lineT || not (identChar (T.index lineT (i + T.length n))) ]

sameFile :: FilePath -> FilePath -> Bool
sameFile a b = normalise a == normalise b

-- | Severity 1 error, 2 warning; at a character offset, or a line and
-- (parser) column.
diag :: Text -> Int -> Maybe Text -> Either Int (Int, Int) -> String -> Value
diag text sev _ at msg =
  let (l, c) = case at of
        Left off -> let before = T.take off text
                        ls = T.splitOn "\n" before
                    in (length ls - 1, T.length (last ls))
        Right (ln, col) -> (ln - 1, columnToIndex (lineOf text (ln - 1)) col)
      lineT = lineOf text l
      (s, e) = wordSpan lineT c
  in object
       [ "range" .= range l (utf16Col lineT s) l (utf16Col lineT e)
       , "severity" .= sev, "source" .= ("milang" :: Text), "message" .= msg ]

range :: Int -> Int -> Int -> Int -> Value
range l1 c1 l2 c2 = object
  [ "start" .= object ["line" .= l1, "character" .= c1]
  , "end" .= object ["line" .= l2, "character" .= c2] ]

-- ── Text positions ──────────────────────────────────────────────────

lineOf :: Text -> Int -> Text
lineOf text n = fromMaybe "" (listToMaybe (drop n (T.splitOn "\n" text)))

-- | The character index of a parser column (1-based, tabs to multiples
-- of 8) in a line.
columnToIndex :: Text -> Int -> Int
columnToIndex line col = go 0 1 (T.unpack line)
  where
    go i c _ | c >= col = i
    go i c ('\t' : r) = go (i + 1) (((c - 1) `div` 8 + 1) * 8 + 1) r
    go i c (_ : r) = go (i + 1) (c + 1) r
    go i _ [] = i

-- | UTF-16 code units before a character index (LSP's columns).
utf16Col :: Text -> Int -> Int
utf16Col line i = sum [if ord ch > 0xFFFF then 2 else 1 | ch <- T.unpack (T.take i line)]

-- | The character index of an LSP column.
fromUtf16 :: Text -> Int -> Int
fromUtf16 line u = go 0 0 (T.unpack line)
  where
    go i n _ | n >= u = i
    go i n (ch : r) = go (i + 1) (n + if ord ch > 0xFFFF then 2 else 1) r
    go i _ [] = i

identChar :: Char -> Bool
identChar ch = isAlphaNum ch || ch == '_' || ch == '\''

-- | The identifier starting at a character index (at least one character).
wordSpan :: Text -> Int -> (Int, Int)
wordSpan line i =
  let n = T.length (T.takeWhile identChar (T.drop i line))
  in (i, i + max 1 n)

-- | The dotted name under a position: its parts up to the one the cursor
-- is in (@a.b.c@ with the cursor on @b@ gives @[a, b]@), and that part's
-- span.
nameAt :: Text -> Int -> Maybe ([Text], (Int, Int))
nameAt line i0 =
  let at k = k >= 0 && k < T.length line && identChar (T.index line k)
      i = if at i0 then i0 else i0 - 1
      chainChar k = k >= 0 && k < T.length line && (identChar (T.index line k) || T.index line k == '.')
  in if not (at i) then Nothing else
       let start = head [j + 1 | j <- [i, i - 1 ..], not (chainChar j)]
           end = head [j | j <- [i ..], not (chainChar j)]
           chain = T.take (end - start) (T.drop start line)
           parts = T.splitOn "." chain
           -- (which part: count the dots before the cursor)
           k = T.count "." (T.take (i - start) chain)
           partStart = start + sum [T.length p + 1 | p <- take k parts]
           part = parts !! k
           startsOk = case T.uncons (head parts) of
             Just (ch, _) -> not (isDigit ch)
             Nothing -> False
       in if T.null part || not startsOk then Nothing
          else Just (take (k + 1) parts, (partStart, partStart + T.length part))

-- ── URIs ────────────────────────────────────────────────────────────

-- (A Windows path's URI is file:///C:/dir/file: the drive after a slash.)
uriToPath :: Text -> FilePath
uriToPath u = case T.stripPrefix "file://" u of
  Just rest -> dropDriveSlash (T.unpack (TE.decodeUtf8With (\_ _ -> Just '?') (B.pack (decode (T.unpack rest)))))
  Nothing -> T.unpack u
  where
    dropDriveSlash ('/' : d : ':' : r) | onWindows && isAlpha d = d : ':' : r
    dropDriveSlash p = p
    decode ('%' : a : b : r) | Just n <- readHex2 [a, b] = fromIntegral n : decode r
    decode (ch : r) = B.unpack (TE.encodeUtf8 (T.singleton ch)) ++ decode r
    decode [] = []
    readHex2 :: String -> Maybe Int
    readHex2 s | all (`elem` ("0123456789abcdefABCDEF" :: String)) s = Just (foldl (\acc ch -> acc * 16 + hexVal ch) 0 s)
               | otherwise = Nothing
    hexVal ch | isDigit ch = ord ch - ord '0'
              | ch >= 'a' = ord ch - ord 'a' + 10
              | otherwise = ord ch - ord 'A' + 10

onWindows :: Bool
onWindows = os == "mingw32"

pathToUri :: FilePath -> Text
pathToUri p = "file://" <> T.pack (concatMap enc (slashes p))
  where
    slashes path | not onWindows = path
                 | otherwise = case map (\ch -> if ch == '\\' then '/' else ch) path of
      d : ':' : r | isAlpha d -> '/' : d : ':' : r
      path' -> path'
    enc ch | isAscii ch && (isAlphaNum ch || ch `elem` ("/-._~" :: String)) = [ch]
           | ch == ':' = [ch]
           | otherwise = concat [ '%' : pad (showHex w "")
                                | w <- B.unpack (TE.encodeUtf8 (T.singleton ch)) ]
    pad s = if length s < 2 then '0' : s else s

-- ── Formatting ──────────────────────────────────────────────────────

-- | The edits `milang fmt` would make: the whole document replaced, or
-- none (already formatted, or the text does not parse).
formatEdits :: FilePath -> Text -> Value
formatEdits file text = case parseProgram file text of
  Right prog
    | out <- formatSource text, out /= text
    , Right prog' <- parseProgram file out, sameProgram prog prog' ->
        let ls = T.splitOn "\n" text
            lastL = length ls - 1
        in A.toJSON [object [ "range" .= range 0 0 lastL (utf16Col (last ls) (T.length (last ls)))
                            , "newText" .= out ]]
  _ -> A.toJSON ([] :: [Value])

-- ── Scopes ──────────────────────────────────────────────────────────

-- | The bindings of the blocks directly in an expression (not those
-- inside the blocks' own bindings).
blocksIn :: Expr -> [Binding]
blocksIn e = case e of
  Record _ bs -> bs
  Namespace bs -> bs
  With x bs -> bs ++ blocksIn x
  _ -> concatMap blocksIn (exprChildren e)

-- | The members of a module or record value.
membersOf :: Expr -> [Binding]
membersOf e = case e of
  Namespace bs -> bs
  Record _ bs -> bs
  With x bs -> bs ++ membersOf x
  _ -> []

isValueB :: Binding -> Bool
isValueB b = bindDomain b `elem` [Value, Lazy]

-- | A name as written: the parser renames a value defined again in a block
-- (and one using an outer one of its name) __outerN_x
writtenName :: Text -> Text
writtenName n = case T.stripPrefix "__outer" n of
  Just rest | (ds, r) <- T.span isDigit rest, not (T.null ds), Just x <- T.stripPrefix "_" r -> x
  _ -> n

generated :: Text -> Bool
generated n = T.null n || "_stmt_" `T.isPrefixOf` n || "_destruct_" `T.isPrefixOf` n

posKey :: Binding -> (Int, Int)
posKey b = maybe (0, 0) (\p -> (srcLine p, srcCol p)) (bindPos b)

-- | The blocks around a position (outermost first): each block's bindings,
-- and the one of them the position is in.
scopesAt :: FilePath -> (Int, Int) -> [Binding] -> [([Binding], Maybe Binding)]
scopesAt file p bs =
  let before = [ b | b <- bs, Just q <- [bindPos b], sameFile (srcFile q) file
               , (srcLine q, srcCol q) <= p ]
      encl = if null before then Nothing else Just (maximumBy (comparing posKey) before)
  in (bs, encl) : case encl of
       Just b | inner <- blocksIn (bindBody b), not (null inner) -> scopesAt file p inner
       _ -> []

data Found
  = Found Binding [Binding]   -- ^ a binding, and the block it is in
  | Param Binding             -- ^ a parameter of this binding

-- | What a name at a position refers to, innermost scope first. A name a
-- lambda or a case binds somewhere in the way is not looked up further
-- (it is probably that).
lookupName :: (Int, Int) -> Text -> [([Binding], Maybe Binding)] -> Maybe Found
lookupName (line, col) n levels = go (reverse levels)
  where
    go [] = Nothing
    go ((bs, encl) : rest) =
      case encl of
        Just e | n `elem` map lamParamName (bindParams e) -> Just (Param e)
        _ -> case pick [b | b <- bs, writtenName (bindName b) == n, isValueB b] of
          Just b -> Just (Found b bs)
          Nothing | Just e <- encl, bindsLocally (bindBody e) -> Nothing
             | otherwise -> go rest
    -- (a value defined again in a block is the new one from its line on:
    -- the name of a definition is it, a use the last on a line before, and
    -- otherwise the first)
    pick cs = case ( [ c | c <- cs, Just q <- [bindPos c], srcLine q == line, srcCol q <= col, col < srcCol q + T.length n ]
                   , [ c | c <- cs, Just q <- [bindPos c], srcLine q < line ] ) of
      (c : _, _) -> Just c
      (_, before@(_ : _)) -> Just (last before)
      _ -> case cs of
        (c : _) -> Just c
        [] -> Nothing
    bindsLocally ex = case ex of
      Lam p body -> lamParamName p == n || bindsLocally body
      Case s alts -> bindsLocally s || or [ n `elem` patNames pat || maybe False bindsLocally g || bindsLocally b
                                          | Alt pat g b <- alts ]
      _ -> any bindsLocally (exprChildren ex)
    patNames pat = case pat of
      PVar v -> [v]
      PRec _ fs -> concatMap (patNames . snd) fs
      PList ps r -> concatMap patNames ps ++ maybe [] pure r
      _ -> []

-- | Follow a dotted name from a position: the first part in the scopes
-- there, the rest as members (in the resolved program, where imports are
-- modules).
resolveChain :: FilePath -> (Int, Int) -> [Binding] -> Maybe [Binding] -> [Text] -> Maybe Found
resolveChain file p bs resolved parts = case parts of
  [] -> Nothing
  [n] -> lookupName p n (scopesAt file p bs)
  (n : more) ->
    let first = lookupName p n (scopesAt file p bs)
        -- (an import's members are in the resolved program)
        firstR = resolved >>= \rbs -> lookupName p n (scopesAt file p rbs)
        start = case (first, firstR) of
          (Just (Found b _), Just (Found rb _)) | null (membersOf (bindBody b)) -> Just rb
          (Just (Found b _), _) -> Just b
          (_, Just (Found rb _)) -> Just rb
          _ -> Nothing
    in start >>= follow more
  where
    follow [] _ = Nothing
    follow (m : rest) b =
      let ms = membersOf (bindBody b)
      in case [x | x <- ms, bindName x == m, isValueB x] of
           (x : _) | null rest -> Just (Found x ms)
                   | otherwise -> follow rest x
           [] -> Nothing

-- | The binding under a position, if the name there is one.
targetAt :: Server -> Text -> Doc -> (Int, Int) -> Maybe ([Text], Maybe Found, (Int, Int), Int)
targetAt _ uri d (line, ch) = do
  let file = uriToPath uri
      lineT = lineOf (dText d) line
      i = fromUtf16 lineT ch
  (parts, sp) <- nameAt lineT i
  let col = columnOf lineT (fst sp)
      bs = case parseProgram file (dText d) of
        Right (Namespace xs) -> Just xs
        _ -> case dResolved d of
          Just (Namespace xs) -> Just xs
          _ -> Nothing
      rbs = case dResolved d of
        Just (Namespace xs) -> Just xs
        _ -> Nothing
  pure (parts, bs >>= \xs -> resolveChain file (line + 1, col) xs rbs parts, sp, line)

-- | The parser column of a character index.
columnOf :: Text -> Int -> Int
columnOf line i = foldl step 1 (T.unpack (T.take i line))
  where step c '\t' = ((c - 1) `div` 8 + 1) * 8 + 1
        step c _ = c + 1

-- ── Hover and definition ────────────────────────────────────────────

hover :: Server -> Text -> Doc -> (Int, Int) -> IO (Maybe Value)
hover srv uri d pos = case targetAt srv uri d pos of
  Nothing -> pure Nothing
  Just (parts, found, (s, e), line) -> do
    let lineT = lineOf (dText d) line
        rng = range line (utf16Col lineT s) line (utf16Col lineT e)
        reply md = Just (object [ "contents" .= object ["kind" .= ("markdown" :: Text), "value" .= md]
                                , "range" .= rng ])
    case found of
      Just (Found b bs) -> do
        src <- sourceOf uri d b
        let md = T.unlines (bindingDoc src bs (bindName b))
        pure (if T.null (T.strip md) then Nothing else reply md)
      Just (Param owner) -> pure $ reply $
        "```milang\n" <> last parts <> "\n```\n\nparameter of `" <> bindName owner <> "`"
      Nothing | [n] <- parts -> pure (libraryDoc srv n >>= reply)
      Nothing -> pure Nothing

definition :: Server -> Text -> Doc -> (Int, Int) -> IO (Maybe Value)
definition srv uri d pos = case targetAt srv uri d pos of
  Just (_, Just found, _, _) -> do
    let b = case found of
          Found x _ -> x
          Param x -> x
    case bindPos b of
      Just p | not ("<" `T.isPrefixOf` T.pack (srcFile p)) -> do
        (tUri, text) <- if sameFile (srcFile p) (uriToPath uri)
          then pure (uri, dText d)
          else do
            abs' <- absoluteFrom (uriToPath uri) (srcFile p)
            t <- readSource abs'
            pure (pathToUri abs', t)
        let lineT = lineOf text (srcLine p - 1)
            c = columnToIndex lineT (srcCol p)
            (s, e) = wordSpan lineT c
        pure $ Just $ object
          [ "uri" .= tUri
          , "range" .= range (srcLine p - 1) (utf16Col lineT s) (srcLine p - 1) (utf16Col lineT e) ]
      _ -> pure Nothing
  _ -> pure Nothing

-- | A module's path as the compiler records it, made absolute (relative
-- ones are from the server's directory, or failing that the document's).
absoluteFrom :: FilePath -> FilePath -> IO FilePath
absoluteFrom docFile p
  | isAbsolute p = pure p
  | otherwise = do
      a <- makeAbsolute p
      ok <- (True <$ (withFile a ReadMode (\_ -> pure ()))) `catch` \(_ :: IOException) -> pure False
      pure (if ok then a else takeDirectory docFile </> p)

readSource :: FilePath -> IO Text
readSource f = TIO.readFile f `catch` \(_ :: IOException) -> pure ""

-- | The source text a binding's position is in.
sourceOf :: Text -> Doc -> Binding -> IO Text
sourceOf uri d b = case bindPos b of
  Just p | sameFile (srcFile p) (uriToPath uri) -> pure (dText d)
         | otherwise -> absoluteFrom (uriToPath uri) (srcFile p) >>= readSource
  Nothing -> pure ""

-- | A builtin's or prelude function's documentation.
libraryDoc :: Server -> Text -> Maybe Text
libraryDoc srv n = case Map.lookup n (svStdlib srv) of
  Just (ty, desc) -> Just ("```milang\n" <> n <> " : " <> ty <> "\n```\n\n" <> desc)
  Nothing ->
    let (src, bs) = ckPrelude (svChecker srv)
        md = T.unlines (bindingDoc src bs n)
    in if T.null (T.strip md) then Nothing else Just md

-- | The reference's table rows: | `name` | `type` | description |
stdlibTable :: Text -> Map.Map Text (Text, Text)
stdlibTable md = Map.fromList
  [ (name, (ty, desc))
  | l <- T.lines md, "| `" `T.isPrefixOf` l
  , (c0 : c1 : rest@(_ : _)) <- [cells l]
  , name <- ticked c0
  , let ty = T.intercalate ", " (ticked c1)
        desc = T.replace "\\|" "|" (T.strip (T.intercalate " | " rest)) ]
  where
    -- (cells split at | not escaped with \)
    cells l = map T.strip (filter (not . T.null . T.strip) (splitBars (T.drop 1 (T.dropWhileEnd (== ' ') l))))
    splitBars t = case T.breakOn "|" t of
      (a, b) | T.null b -> [a]
             | "\\" `T.isSuffixOf` a -> case splitBars (T.drop 1 b) of
                 (x : xs) -> (a <> "|" <> x) : xs
                 [] -> [a]
             | otherwise -> a : splitBars (T.drop 1 b)
    ticked c = [ t | (i, t) <- zip [0 :: Int ..] (T.splitOn "`" c), odd i, not (T.null t) ]

-- ── Symbols ─────────────────────────────────────────────────────────

-- | DocumentSymbols for a block's bindings, given the last line (1-based)
-- the block can reach.
symbols :: Text -> Int -> [Binding] -> [Value]
symbols text endLine bs =
  let placed = sortOn posKey [b | b <- bs, Just _ <- [bindPos b]]
      starts = map (fst . posKey) placed
      ends = zipWith (\_ next -> max 1 (next - 1)) placed (drop 1 starts ++ [endLine + 1])
  in [ sym b (max l e)
     | (b, e) <- zip placed ends, isValueB b, not (generated (bindName b))
     , let l = fst (posKey b) ]
  where
    sym b e =
      let (l, c) = posKey b
          lineT = lineOf text (l - 1)
          i = columnToIndex lineT c
          (s, en) = wordSpan lineT i
          lastT = lineOf text (e - 1)
          kind :: Int
          kind | isImportish (bindBody b) = 2
               | not (null (bindParams b)) || isLam (bindBody b) = 12
               | startsUpper (bindName b) = 23
               | otherwise = 13
          children = symbols text e (blocksIn (bindBody b))
      in object $
           [ "name" .= writtenName (bindName b), "kind" .= kind
           , "range" .= range (l - 1) 0 (e - 1) (utf16Col lastT (T.length lastT))
           , "selectionRange" .= range (l - 1) (utf16Col lineT s) (l - 1) (utf16Col lineT en) ]
           ++ ["children" .= children | not (null children), not (isImportish (bindBody b))]
    isLam (Lam _ _) = True
    isLam _ = False
    startsUpper t = maybe False (isUpper . fst) (T.uncons t)
    isImportish ex = case ex of
      Import _ -> True
      App (App (Name "import'") _) _ -> True
      FieldAccess x _ -> isImportish x
      _ -> False
