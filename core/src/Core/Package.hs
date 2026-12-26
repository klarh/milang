{-# LANGUAGE ScopedTypeVariables #-}
-- | Packages fetched from git repositories.
--
-- An import of a package names a repository, a path inside it and a tag:
--
-- > import' "git+https://example.com/repo.git//json@v1.2" (sha256 = "...")
-- > import' "github:owner/repo/json@1.2" (sha256 = "...")
--
-- The repository at that tag is fetched whole (once for every package taken
-- from it) and identified by a hash of its files: the pin. Within it a
-- package's modules import each other by relative path, as local files do.
module Core.Package
  ( GitSpec(..)
  , isGitSpec
  , parseGitSpec
  , matchTag
  , listTags
  , newestTag
  , releaseTags
  , versionKey
  , majorKey
  , fetchPackage
  , packageEntry
  , packageCacheDir
  , packageRootOf
  , treeHash
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Base16 as B16
import qualified Crypto.Hash.SHA256 as SHA256
import Control.Exception (catch, IOException, SomeException, try)
import Control.Monad (forM, when)
import Data.Char (isDigit)
import Data.List (isPrefixOf, isSuffixOf, sort, intercalate, stripPrefix)
import System.Directory
import System.Environment (getEnvironment)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), splitDirectories, joinPath, takeFileName, dropTrailingPathSeparator)
import System.Process (proc, readCreateProcessWithExitCode, CreateProcess(..))
import Data.Time.Clock.POSIX (getPOSIXTime)

-- | A package import: the repository's git URL, the path inside it (empty
-- for the whole repository) and the tag (or the end of one) to take; no tag
-- means the repository's default branch.
data GitSpec = GitSpec
  { gsRepo :: String
  , gsPath :: [String]
  , gsTag  :: Maybe String
  } deriving (Show, Eq)

isGitSpec :: String -> Bool
isGitSpec s = "git+" `isPrefixOf` s || "github:" `isPrefixOf` s

-- | git+URL[//path][@tag] or github:owner/repo[/path][@tag].
parseGitSpec :: String -> Either String GitSpec
parseGitSpec s
  | Just rest <- stripPrefix "github:" s = do
      let (body, tag) = splitTag rest
      case splitOn '/' body of
        (owner : repo : path) | not (null owner), not (null repo) ->
          spec ("https://github.com/" ++ owner ++ "/" ++ repo) path tag
        _ -> Left ("package import " ++ show s ++ ": expected github:owner/repo[/path][@tag]")
  | Just rest <- stripPrefix "git+" s = do
      let (body, tag) = splitTag rest
      (scheme, afterScheme) <- case breakOn "://" body of
        Just (sc, r) -> Right (sc ++ "://", r)
        Nothing -> Left ("package import " ++ show s ++ ": expected git+scheme://... (https, ssh, file)")
      let (repoPart, path) = case breakOn "//" afterScheme of
            Just (r, p) -> (r, splitOn '/' p)
            Nothing -> (afterScheme, [])
      spec (scheme ++ repoPart) path tag
  | otherwise = Left ("not a package import: " ++ show s)
  where
    spec repo path tag
      | any (`elem` ["..", "."]) path' =
          Left ("package import " ++ show s ++ ": the path inside the repository may not contain . or ..")
      | tag == Just "" = Left ("package import " ++ show s ++ ": empty tag after @")
      | otherwise = Right (GitSpec repo path' tag)
      where path' = filter (not . null) path
    -- the tag follows the last @ after the last / (so user@host in an ssh
    -- URL is not taken for one)
    splitTag str =
      let (revAfter, revBefore) = break (== '/') (reverse str)
          afterSlash = reverse revAfter
          beforeSlash = reverse revBefore
      in case break (== '@') (reverse afterSlash) of
           (revTag, '@' : revName) -> (beforeSlash ++ reverse revName, Just (reverse revTag))
           _ -> (str, Nothing)

-- | The repository's tag a spec's tag names: the tag itself, or else the one
-- tag ending in it after a boundary (not a digit or '.'), so "1.2" finds
-- v1.2 or json-1.2 but not 11.2 or 0.1.2.
matchTag :: String -> [String] -> Either String String
matchTag want tags
  | want `elem` tags = Right want
  | otherwise = case filter ends tags of
      [t] -> Right t
      [] -> Left ("no tag matches @" ++ want ++ available)
      ts -> Left ("@" ++ want ++ " matches several tags (" ++ intercalate ", " (sort ts)
                  ++ "); write more of the tag")
  where
    ends t = want `isSuffixOf` t &&
      let before = take (length t - length want) t
      in null before || not (isDigit (last before) || last before == '.')
    available
      | null tags = " (the repository has no tags)"
      | otherwise = " (tags: " ++ intercalate ", " (take 20 (sort tags))
                    ++ (if length tags > 20 then ", ..." else "") ++ ")"

-- | A repository's tags.
listTags :: String -> IO (Either String [String])
listTags repo = do
  r <- git ["ls-remote", "--tags", "--refs", "--", repo]
  pure $ fmap (\out -> [ t | l <- lines out, (_ : ref : _) <- [words l]
                           , Just t <- [stripPrefix "refs/tags/" ref] ]) r

-- | A tag's parts, for ordering versions: runs of digits compare as
-- numbers, so v1.10 comes after v1.9.
versionKey :: String -> [Either Integer String]
versionKey [] = []
versionKey s@(c : _)
  | isDigit c = let (d, rest) = span isDigit s in Left (read d) : versionKey rest
  | otherwise = let (o, rest) = break isDigit s in Right o : versionKey rest

-- | The major part of a version tag: its first number, or its first two
-- when that is 0 (0.3 and 0.4 are as incompatible as 1.x and 2.x, as in
-- semver)
majorKey :: String -> [Integer]
majorKey t = case [ n | Left n <- versionKey t ] of
  (0 : m : _) -> [0, m]
  (m : _) -> [m]
  [] -> []

-- | The newest tag of the same series as a tag, if newer than it: the
-- series is the tags with the same text before the first digit (v, json-,
-- release-, ...); when the tag is only digits and dots after that, so must
-- the others be (v1.3, not v1.3-rc1).
newestTag :: String -> [String] -> Maybe String
newestTag cur tags = case filter sameSeries tags of
  [] -> Nothing
  ts -> let best = maximumOn versionKey ts
        in if versionKey best > versionKey cur then Just best else Nothing
  where
    (prefix, rest) = break isDigit cur
    plain = all (\c -> isDigit c || c == '.') rest
    sameSeries t = case stripPrefix prefix t of
      Just r@(d : _) | isDigit d -> not plain || all (\c -> isDigit c || c == '.') r
      _ -> False

-- | The tags that look like releases of a package named n, newest first:
-- a version (digits and dots) after n with -, / or _ (and v), or, when the
-- repository has no tags of n's own, after nothing or v. They are ordered by
-- the version alone.
releaseTags :: String -> [String] -> [String]
releaseTags n tags = case versions own of
    [] -> versions generic
    vs -> vs
  where
    own = [ n ++ sep ++ v | sep <- ["-", "/", "_"], v <- ["", "v"] ]
    generic = ["", "v", "V"]
    versions prefixes = map snd (reverse (sort
      [ (versionKey r, t) | t <- tags, Just r <- [firstJust [ release t p | p <- prefixes ]] ]))
    release t p = case stripPrefix p t of
      Just r@(d : _) | isDigit d, all (\c -> isDigit c || c == '.') r -> Just r
      _ -> Nothing
    firstJust xs = case [ x | Just x <- xs ] of
      (x : _) -> Just x
      [] -> Nothing

maximumOn :: Ord b => (a -> b) -> [a] -> a
maximumOn f = foldr1 (\a b -> if f a >= f b then a else b)

-- | Where fetched repositories are kept, each under its hash.
packageCacheDir :: IO FilePath
packageCacheDir = (</> "pkg") <$> getXdgDirectory XdgCache "milang"

-- | The root of the fetched repository a path lies in, if it lies in one.
packageRootOf :: FilePath -> IO (Maybe FilePath)
packageRootOf p = do
  base <- packageCacheDir
  let baseParts = splitDirectories base
      parts = splitDirectories p
  pure $ case stripPrefix baseParts parts of
    Just (h : _) | length h == 64 -> Just (joinPath (baseParts ++ [h]))
    _ -> Nothing

-- | The repository a spec names, fetched (unless the pin is already in the
-- cache): its directory and hash, which the caller checks against the pin.
-- The cache remembers which repository and tag each hash was fetched for, so
-- an import whose tag was changed but not its pin is fetched again (and then
-- fails the pin) instead of quietly getting the old files.
fetchPackage :: Bool -> Maybe String -> GitSpec -> IO (Either String (FilePath, String))
fetchPackage noCache pin gs = do
  base <- packageCacheDir
  createDirectoryIfMissing True base
  let source = gsRepo gs ++ maybe "" ("@" ++) (gsTag gs)
      record = base </> "sources" </> hashString source
  cached <- case pin of
    Just h | not noCache, isHash h -> do
      e <- doesDirectoryExist (base </> h)
      seen <- (lines <$> readFile' record) `catch` \(_ :: IOException) -> pure []
      pure (if e && h `elem` seen then Just (base </> h, h) else Nothing)
    _ -> pure Nothing
  case cached of
    Just r -> pure (Right r)
    Nothing -> do
      tagE <- case gsTag gs of
        Nothing -> pure (Right Nothing)
        Just want -> fmap Just . (>>= matchTag want) <$> listTags (gsRepo gs)
      case tagE of
        Left err -> pure (Left (gsRepo gs ++ ": " ++ err))
        Right tag -> do
         -- the commit the tag or default branch is at now: if that commit
         -- was fetched before, its hash is known and nothing is cloned
         commit <- remoteCommit (gsRepo gs) tag
         let commitRecord = (\c -> base </> "commits" </> hashString (gsRepo gs ++ "@" ++ c)) <$> commit
         known <- case commitRecord of
           Just cr | not noCache -> do
             h <- (filter (not . null) . lines <$> readFile' cr) `catch` \(_ :: IOException) -> pure []
             case h of
               [hh] -> do
                 e <- doesDirectoryExist (base </> hh)
                 pure (if e then Just hh else Nothing)
               _ -> pure Nothing
           _ -> pure Nothing
         case known of
          Just h -> do
            createDirectoryIfMissing True (base </> "sources")
            appendFile record (h ++ "\n") `catch` \(_ :: IOException) -> pure ()
            pure (Right (base </> h, h))
          Nothing -> do
            stamp <- show . (round :: Double -> Integer) . (* 1e6) . realToFrac <$> getPOSIXTime
            let tmp = base </> ("tmp-" ++ stamp ++ "-" ++ take 8 (hashString (gsRepo gs ++ show tag)))
            r <- git (["clone", "--quiet", "--depth", "1", "-c", "advice.detachedHead=false"]
                      ++ maybe [] (\t -> ["--branch", t]) tag ++ ["--", gsRepo gs, tmp])
            case r of
              Left err -> do
                removeQuietly tmp
                pure (Left ("fetching " ++ gsRepo gs ++ maybe "" (" at " ++) tag ++ ": " ++ err))
              Right _ -> do
                removeQuietly (tmp </> ".git")
                h <- treeHash tmp
                let dest = base </> h
                there <- doesDirectoryExist dest
                if there
                  then removeQuietly tmp
                  else renameDirectory tmp dest `catch` \(_ :: IOException) -> removeQuietly tmp
                createDirectoryIfMissing True (base </> "sources")
                appendFile record (h ++ "\n") `catch` \(_ :: IOException) -> pure ()
                case commitRecord of
                  Just cr -> do
                    createDirectoryIfMissing True (base </> "commits")
                    writeFile cr (h ++ "\n") `catch` \(_ :: IOException) -> pure ()
                  Nothing -> pure ()
                pure (Right (dest, h))
  where
    isHash h = length h == 64 && all (`elem` ("0123456789abcdef" :: String)) h

-- | The module a package's path names inside its repository: for path p
-- ending in n (n = the repository's name for the whole repository), the
-- first of p/n.mi, p/src/n.mi and p/main.mi.
packageEntry :: GitSpec -> FilePath -> IO (Either String FilePath)
packageEntry gs root = do
  let n = case reverse (gsPath gs) of
            (x : _) -> x
            [] -> stripGit (takeFileName (dropTrailingPathSeparator (gsRepo gs)))
      p = joinPath (root : gsPath gs)
      candidates = [p </> (n ++ ".mi"), p </> "src" </> (n ++ ".mi"), p </> "main.mi"]
  found <- filterM' doesFileExist candidates
  pure $ case found of
    (f : _) -> Right f
    [] -> Left ("package " ++ gsRepo gs ++ (if null (gsPath gs) then "" else "//" ++ intercalate "/" (gsPath gs))
                ++ ": no module found (looked for "
                ++ intercalate ", " [ drop (length root + 1) c | c <- candidates ] ++ ")")
  where
    stripGit s = maybe s reverse (stripPrefix (reverse ".git") (reverse s))
    filterM' f = fmap concat . mapM (\x -> (\b -> [x | b]) <$> f x)

-- | A hash of a directory's files: their paths (sorted) and contents, and
-- the targets of symbolic links. The same files give the same hash however
-- they were fetched.
treeHash :: FilePath -> IO String
treeHash root = do
  entries <- walk ""
  pure (hashBytes (BS.concat (sort entries)))
  where
    walk rel = do
      names <- sort <$> listDirectory (root </> rel)
      concat <$> forM names (\n -> do
        let r = if null rel then n else rel ++ "/" ++ n
            full = root </> r
        link <- pathIsSymbolicLink full
        if link
          then do
            t <- getSymbolicLinkTarget full
            pure [BS8.pack (r ++ "\0L" ++ t ++ "\n")]
          else do
            isDir <- doesDirectoryExist full
            if isDir
              then walk r
              else do
                c <- BS.readFile full
                pure [BS8.pack (r ++ "\0F") <> BS8.pack (hashBytes c) <> BS8.pack "\n"])

readFile' :: FilePath -> IO String
readFile' f = do
  s <- readFile f
  length s `seq` pure s

hashBytes :: BS.ByteString -> String
hashBytes = BS8.unpack . B16.encode . SHA256.hash

hashString :: String -> String
hashString = hashBytes . BS8.pack

-- | The commit a tag (Nothing: the default branch) of a repository is at,
-- if git can say
remoteCommit :: String -> Maybe String -> IO (Maybe String)
remoteCommit repo tag = do
  r <- git (["ls-remote", "--", repo] ++ [maybe "HEAD" ("refs/tags/" ++) tag])
  pure $ case r of
    Right out -> case [ w | l <- lines out, (w : _) <- [words l] ] of
      (c : _) | length c >= 40 -> Just c
      _ -> Nothing
    Left _ -> Nothing

git :: [String] -> IO (Either String String)
git args = do
  env0 <- getEnvironment
  let env' = ("GIT_TERMINAL_PROMPT", "0") : filter ((/= "GIT_TERMINAL_PROMPT") . fst) env0
  r <- try (readCreateProcessWithExitCode (proc "git" args) { env = Just env' } "")
  case r of
    Left (e :: SomeException) -> pure (Left ("could not run git: " ++ show e))
    Right (ExitSuccess, out, _) -> pure (Right out)
    Right (ExitFailure c, _, err) -> pure (Left ("git " ++ head args ++ " failed (exit " ++ show c ++ ")"
                                                 ++ (if null err then "" else ": " ++ trim err)))
  where trim = reverse . dropWhile (`elem` ("\n " :: String)) . reverse

removeQuietly :: FilePath -> IO ()
removeQuietly p = do
  e <- doesPathExist p
  when e $ removePathForcibly p `catch` \(_ :: IOException) -> pure ()

breakOn :: String -> String -> Maybe (String, String)
breakOn pat = go ""
  where
    go acc rest
      | pat `isPrefixOf` rest = Just (reverse acc, drop (length pat) rest)
      | null rest = Nothing
      | otherwise = go (head rest : acc) (tail rest)

splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (w, []) -> [w]
  (w, _ : rest) -> w : splitOn c rest
