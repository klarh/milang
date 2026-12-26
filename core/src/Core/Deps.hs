{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | milang add and milang update: a project's package imports, kept in an
-- ordinary module (deps.mi by default) that the project imports.
module Core.Deps
  ( AddOpts(..)
  , UpdateOpts(..)
  , cmdAdd
  , cmdUpdate
  , pinImport
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Control.Exception (onException)
import Control.Monad (foldM, forM, unless, when)
import Data.Char (isAlphaNum, isDigit, isLower, isSpace, toLower)
import Data.IORef
import Data.List (isPrefixOf, isSuffixOf, nub)
import System.Directory (doesFileExist)
import System.Exit (exitFailure)
import System.FilePath (takeFileName, takeDirectory, dropTrailingPathSeparator, (</>))
import System.IO (hPutStrLn, stderr)
import Text.Megaparsec (errorBundlePretty)

import Core.Syntax
import Core.Parser (parseProgram)
import Core.Package

data AddOpts = AddOpts
  { addSpec :: String
  , addAs   :: Maybe String
  , addFile :: FilePath
  }

data UpdateOpts = UpdateOpts
  { updNames  :: [String]
  , updFile   :: FilePath
  , updDryRun :: Bool
  , updMajor  :: Bool        -- ^ also move to a new major version
  , updCheck  :: [FilePath]  -- ^ programs to compile against the new versions
  , updNoCheck :: Bool
  }

-- | Add a package import to the dependency file: without a tag, the
-- package's newest release tag (or, with none, the default branch).
cmdAdd :: Bool -> AddOpts -> IO ()
cmdAdd noCache opts = do
  let spec0 = addSpec opts
      file = addFile opts
  gs0 <- orDie (parseGitSpec spec0)
  exists <- doesFileExist file
  src <- if exists then TIO.readFile file else pure ""
  names <- if exists then map fst . depEntries <$> orDie (parseFile file src) else pure []
  let name = maybe (packageName gs0) id (addAs opts)
  unless (validName name) $ die' ("\"" ++ name ++ "\" is not a name for a binding; choose one with --as")
  when (name `elem` names) $
    die' (file ++ " already has " ++ name ++ "; use milang update to change it, or --as to add it under another name")
  (spec, gs) <- case gsTag gs0 of
    Just _ -> pure (spec0, gs0)
    Nothing -> do
      tags <- listTags (gsRepo gs0) >>= orDie . either (Left . ((gsRepo gs0 ++ ": ") ++)) Right
      case releaseTags (packageName gs0) tags of
        (t : _) -> pure (spec0 ++ "@" ++ t, gs0 { gsTag = Just t })
        [] -> do
          putStrLn ("(" ++ gsRepo gs0 ++ " has no release tags: using its default branch)")
          pure (spec0, gs0)
  (root, h) <- fetchPackage noCache Nothing gs >>= orDie
  _ <- packageEntry gs root >>= orDie
  let line = T.pack (name ++ " = import' \"" ++ spec ++ "\" (sha256 = \"" ++ h ++ "\")\n")
      header = if exists then "" else "-- Package dependencies (milang add, milang update)\n"
      sep = if T.null src || "\n" `T.isSuffixOf` src then "" else "\n"
  TIO.writeFile file (src <> sep <> header <> line)
  putStrLn ("Added " ++ name ++ " = " ++ spec)
  unless exists $ putStrLn ("Created " ++ file ++ "; use it with deps = import \"" ++ file ++ "\", then deps." ++ name)

-- | Move the dependency file's package imports to the newest tag of their
-- series with the same major version (v1.2 -> v1.10, json-1.2 -> json-1.3,
-- but not v1.2 -> v2.0 without --major; for 0.y, the same 0.y), and those
-- on a default branch to its newest commit, with new pins. Then the
-- project's programs (--check, or main.mi) are compiled against them: an
-- update they do not compile with is undone and reported.
cmdUpdate :: Bool -> (FilePath -> IO (Either String ())) -> UpdateOpts -> IO ()
cmdUpdate noCache checkProgram opts = do
  let file = updFile opts
  exists <- doesFileExist file
  unless exists $ die' ("no " ++ file ++ " here (milang add creates it)")
  src <- TIO.readFile file
  entries0 <- depEntries <$> orDie (parseFile file src)
  let unknown = [ n | n <- updNames opts, n `notElem` map fst entries0 ]
  unless (null unknown) $ die' (file ++ " has no package import named " ++ unwords unknown)
  let entries = [ e | e@(n, _) <- entries0, null (updNames opts) || n `elem` updNames opts ]
  when (null entries) $ putStrLn ("No package imports in " ++ file ++ ".")
  tagMemo <- newIORef Map.empty
  fetchMemo <- newIORef Map.empty
  let tagsOf repo = do
        m <- readIORef tagMemo
        case Map.lookup repo m of
          Just r -> pure r
          Nothing -> do
            r <- listTags repo
            modifyIORef tagMemo (Map.insert repo r)
            pure r
      fetchOf gs = do
        let key = (gsRepo gs, gsTag gs)
        m <- readIORef fetchMemo
        case Map.lookup key m of
          Just r -> pure r
          Nothing -> do
            r <- fmap snd <$> fetchPackage noCache Nothing gs
            modifyIORef fetchMemo (Map.insert key r)
            pure r
  results <- forM entries $ \(name, (spec, oldHash)) -> case parseGitSpec spec of
    Left err -> pure (name, Left err)
    Right gs -> case gsTag gs of
      Nothing
        | updDryRun opts -> pure (name, Right (Nothing, "would fetch its default branch again"))
        | otherwise -> do
            r <- fetchOf gs
            pure $ (,) name $ case r of
              Left err -> Left err
              Right h | Just h == oldHash -> Right (Nothing, "up to date (default branch)")
                      | otherwise -> Right (Just (spec, h), "default branch: new commit")
      Just suffix -> do
        tagsE <- tagsOf (gsRepo gs)
        case tagsE >>= \tags -> (,) tags <$> matchTag suffix tags of
          Left err -> pure (name, Left err)
          Right (tags, cur) -> let
              compatible = [ t | t <- tags, updMajor opts || majorKey t == majorKey cur ]
              -- (a newer major version left alone)
              beyond = case newestTag cur tags of
                Just t | majorKey t /= majorKey cur, not (updMajor opts) ->
                  "; " ++ t ++ " is out (a new major version: milang update --major " ++ name ++ ")"
                _ -> ""
            in case newestTag cur compatible of
            Nothing
              | oldHash /= Nothing || updDryRun opts -> pure (name, Right (Nothing, "up to date (" ++ cur ++ ")" ++ beyond))
              | otherwise -> do
                  r <- fetchOf gs
                  pure (name, fmap (\h -> (Just (spec, h), "pinned (" ++ cur ++ ")" ++ beyond)) r)
            Just new -> do
              let newSuffix = suffixFor suffix cur new tags
                  newSpec = take (length spec - length suffix) spec ++ newSuffix
                  msg = cur ++ " -> " ++ new ++ beyond
              if updDryRun opts
                then pure (name, Right (Nothing, msg))
                else do
                  r <- fetchOf gs { gsTag = Just new }
                  pure (name, fmap (\h -> (Just (newSpec, h), msg)) r)
  let changes = [ (name, (spec, new)) | (name, Right (Just new, _)) <- results
                                      , Just (spec, _) <- [lookup name entries] ]
      apply t cs = foldl (\acc (old, (newSpec, h)) -> rewriteImport acc old newSpec h) t (nub (map snd cs))
  checks <- if updNoCheck opts || null changes then pure [] else
    if null (updCheck opts) then do
      let dflt = takeDirectory file </> "main.mi"
      e <- doesFileExist dflt
      unless e $ putStrLn ("(no main.mi next to " ++ file ++ " to compile against the new versions; name programs with --check)")
      pure [ dflt | e ]
    else pure (updCheck opts)
  let checkAll = do
        rs <- forM checks $ \f -> fmap indent . either Just (const Nothing) <$> checkProgram f
        pure [ r | Just r <- rs ]
      indent = unlines . map ("    " ++) . take 12 . lines
  -- write the new pins, compile, and undo the ones that break a program
  -- (all at once first; if that fails, one at a time)
  failed <- if null checks then do
      when (apply src changes /= src) $ TIO.writeFile file (apply src changes)
      pure []
    else flip onException (TIO.writeFile file src) $ do
      TIO.writeFile file (apply src changes)
      errs <- checkAll
      if null errs then pure [] else
        if length changes == 1 then do
          TIO.writeFile file src
          pure [ (fst c, concat errs) | c <- changes ]
        else do
          TIO.writeFile file src
          (_, bad) <- foldM (\(t, bad) c -> do
              let t' = apply t [c]
              TIO.writeFile file t'
              es <- checkAll
              if null es then pure (t', bad) else do
                TIO.writeFile file t
                pure (t, bad ++ [(fst c, concat es)])) (src, []) changes
          pure bad
  mapM_ (\(name, r) -> case r of
           Left err -> hPutStrLn stderr (name ++ ": " ++ err)
           Right (_, msg) -> case lookup name failed of
             Nothing -> putStrLn (name ++ ": " ++ msg)
             Just errs -> hPutStrLn stderr (name ++ ": " ++ msg ++ " breaks the build, so it is left as it was:\n" ++ errs)) results
  unless (null checks || length failed == length changes) $
    putStrLn ("(compiled " ++ unwords checks ++ " with the new versions)")
  when (updDryRun opts && any (either (const False) (const True) . snd) results) $
    putStrLn "(dry run: nothing changed)"
  unless (all (either (const False) (const True) . snd) results && null failed) exitFailure

-- | The suffix to write for a new tag in the style the old one was written:
-- the whole tag if it was, else what follows the same leading text (so
-- @1.2 for v1.2 becomes @1.3 for v1.3), if that still names only it.
suffixFor :: String -> String -> String -> [String] -> String
suffixFor suffix cur new tags
  | suffix == cur = new
  | dropped `isPrefixOf` new, Right t <- matchTag short tags, t == new = short
  | otherwise = new
  where
    dropped = take (length cur - length suffix) cur
    short = drop (length dropped) new

-- | The dependency file's top-level package imports: name, spec and pin.
depEntries :: Expr -> [(String, (String, Maybe String))]
depEntries (Namespace bs) =
  [ (T.unpack (bindName b), (s, h))
  | b <- bs, bindDomain b == Value, Just (s, h) <- [packageImport (bindBody b)] ]
  where
    packageImport (Import p) | isGitSpec (T.unpack p) = Just (T.unpack p, Nothing)
    packageImport (App (App (Name "import'") (StringLit p)) (Record _ os))
      | isGitSpec (T.unpack p) =
          Just (T.unpack p, case [ v | Binding { bindName = "sha256", bindBody = StringLit v } <- os ] of
                              (v : _) -> Just (T.unpack v)
                              [] -> Nothing)
    packageImport _ = Nothing
depEntries _ = []

-- | Replace an import's spec, and its pin (adding one if it has none).
rewriteImport :: T.Text -> String -> String -> String -> T.Text
rewriteImport src old new h = pinImport (go src) new h
  where
    oldLit = "\"" <> T.pack old <> "\""
    newLit = "\"" <> T.pack new <> "\""
    go t = case T.breakOn oldLit t of
      (before, rest)
        | T.null rest -> t
        | otherwise ->
            let after = T.drop (T.length oldLit) rest
            in before <> newLit <> replacePin after
    -- the sha256 in the options record right after the spec, if any
    replacePin after =
      let (ws, r) = T.span isSpace after
      in case T.stripPrefix "(" r of
           Just body | (record, close) <- T.breakOn ")" body
                     , (pre, shaRest) <- T.breakOn "sha256" record
                     , not (T.null shaRest)
                     , (eq, q) <- T.breakOn "\"" shaRest
                     , Just afterQ <- T.stripPrefix "\"" q ->
               let rest' = T.drop 1 (T.dropWhile (/= '"') afterQ)
               in ws <> "(" <> pre <> eq <> "\"" <> T.pack h <> "\"" <> rest' <> go' close
           _ -> go after
    go' = go

-- | Rewrite a source text to add sha256 to an import:
--   import "url"            → import' "url" (sha256 = "hash")
--   import' "url" (opts)    → import' "url" (sha256 = "hash"; opts)
-- An import' whose record already has a sha256 is left alone.
pinImport :: T.Text -> String -> String -> T.Text
pinImport src url hash = addToRecords (T.replace importPat replacement src)
  where
    urlT = T.pack url
    shaField = "sha256 = \"" <> T.pack hash <> "\""
    importPat = "import \"" <> urlT <> "\""
    primePat = "import' \"" <> urlT <> "\""
    replacement = primePat <> " (" <> shaField <> ")"
    addToRecords t = case T.breakOn primePat t of
      (before, rest)
        | T.null rest -> t
        | otherwise ->
            let afterPat = T.drop (T.length primePat) rest
            in before <> primePat <> case openRecord afterPat of
                 Just (opening, body)
                   | not ("sha256" `T.isInfixOf` T.takeWhile (/= ')') body) ->
                       opening <> fieldFor body <> addToRecords body
                 _ -> addToRecords afterPat
    -- whitespace and "(": returns that text and what follows
    openRecord s = do
      let (ws1, r1) = T.span isSpace s
      r2 <- T.stripPrefix "(" r1
      pure (ws1 <> "(", r2)
    fieldFor body
      | ")" `T.isPrefixOf` T.stripStart body = shaField
      | "\n" `T.isPrefixOf` T.dropWhile (== ' ') body =
          -- multi-line record: a new first line, indented like the next one
          let nextLine = T.takeWhile (/= '\n') (T.drop 1 (T.dropWhile (/= '\n') body))
          in "\n" <> T.takeWhile (== ' ') nextLine <> shaField
      | otherwise = shaField <> "; "

-- | The name a package is added under: its path's last part (or the
-- repository's name), as a binding name.
packageName :: GitSpec -> String
packageName gs =
  let raw = case reverse (gsPath gs) of
        (x : _) -> x
        [] -> let n = takeFileName (dropTrailingPathSeparator (gsRepo gs))
              in if ".git" `isSuffixOf` n then take (length n - 4) n else n
      cleaned = [ if isAlphaNum c || c == '_' then toLower c else '_' | c <- raw ]
  in case cleaned of
       (c : _) | isDigit c -> "p" ++ cleaned
       [] -> "pkg"
       _ -> cleaned

validName :: String -> Bool
validName (c : cs) = (isLower c || c == '_') && all (\x -> isAlphaNum x || x == '_' || x == '\'') cs
validName [] = False

parseFile :: FilePath -> T.Text -> Either String Expr
parseFile file src = either (Left . errorBundlePretty) Right (parseProgram file src)

orDie :: Either String a -> IO a
orDie = either die' pure

die' :: String -> IO a
die' msg = hPutStrLn stderr ("error: " ++ msg) >> exitFailure
