{-# LANGUAGE OverloadedStrings #-}
-- | milang api: a module's public surface (the names a user of it can
-- reach, with what can be told about each from the source), and the
-- difference between two versions of it, with the release it calls for:
--
--   * a name removed, or changed in a way code using it can notice (its
--     number of arguments, its declared type, a constructor or its fields,
--     the fields of a record) -> a major release;
--   * only names (or record fields) added -> a minor release;
--   * neither -> a patch release.
--
-- (A version 0.y counts y as its major part, as semver's 0.y.z does.)
--
-- It works from the source alone, like milang doc: modules a module
-- imports by relative path (within the same root) are followed, so names
-- re-exported from them are part of the surface; other imports (std,
-- URLs, packages, C headers) are recorded as what they import.
module Core.Api
  ( Entry(..)
  , Sig(..)
  , Change(..)
  , Bump(..)
  , apiOfFile
  , renderEntry
  , diffApi
  , renderChange
  , overallBump
  , nextVersion
  , ApiOpts(..)
  , cmdApi
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Char (isDigit, isUpper)
import Data.IORef
import Data.List (intercalate, isPrefixOf, sortOn, nub)
import System.Directory (canonicalizePath, doesFileExist, makeAbsolute)
import System.Exit (ExitCode(..), exitFailure)
import System.FilePath ((</>), takeDirectory, takeBaseName, makeRelative, isAbsolute)
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Text.Megaparsec (errorBundlePretty)

import Core.Syntax
import Core.Parser (parseProgram)
import Core.Package (isGitSpec, parseGitSpec, fetchPackage, packageEntry, majorKey, matchTag, releaseTags)

-- | What a public name is
data Sig
  = SFun [T.Text]             -- ^ a function, with its parameters
  | SValue                    -- ^ any other value
  | SRecord [T.Text]          -- ^ a record (its fields are entries too)
  | SUnion [(T.Text, [T.Text])] -- ^ a union type: constructors and their fields
  | SImport T.Text            -- ^ a module from elsewhere (std, URL, package, C header)
  | SLocal                    -- ^ a module of the same package (its names are entries)
  | SCName                    -- ^ a C function or constant picked by an import's filter
  deriving (Show, Eq)

data Entry = Entry
  { entName  :: T.Text          -- ^ dotted path: name, or module.name
  , entSig   :: Sig
  , entType  :: Maybe T.Text    -- ^ its :: annotation
  , entTrait :: Maybe T.Text    -- ^ its :~ annotation
  } deriving (Show, Eq)

data Bump = Patch | Minor | Major deriving (Show, Eq, Ord)

data Change = Change
  { chBump :: Bump
  , chName :: T.Text
  , chWhat :: String
  } deriving (Show, Eq)

-- | The public surface of a module file: names in source order. Relative
-- imports are followed while they stay under root.
apiOfFile :: FilePath -> FilePath -> IO (Either String [Entry])
apiOfFile root file = do
  rootC <- canonicalizePath root
  seen <- newIORef Set.empty
  let go prefix f = do
        fc <- canonicalizePath f
        visited <- readIORef seen
        if Set.member fc visited then pure (Right []) else do
          modifyIORef seen (Set.insert fc)
          src <- TIO.readFile fc
          case parseProgram fc src of
            Left err -> pure (Left (errorBundlePretty err))
            Right (Namespace bs) -> moduleEntries prefix (takeDirectory fc) src bs
            Right _ -> pure (Right [])
      moduleEntries prefix dir src bs = do
        let srcLines = T.lines src
            -- (an annotation as written, when it is on one line)
            written b op = case bindPos b of
              Just p | srcLine p >= 1, srcLine p <= length srcLines
                     , (_, r) <- T.breakOn op (srcLines !! (srcLine p - 1)), not (T.null r) ->
                  Just (T.strip (T.drop (T.length op) r))
              _ -> Nothing
            typeOf n d = case [ maybe (T.pack (prettyExpr 0 (bindBody b))) id (written b (if d == Type then "::" else ":~"))
                              | b <- bs, bindName b == n, bindDomain b == d ] of
              (t : _) -> Just t
              [] -> Nothing
            importTmps = Set.fromList [ bindName b | b <- bs, isImportExpr (bindBody b), "_destruct_" `T.isPrefixOf` bindName b ]
            picked e = case e of
              FieldAccess (Name t) _ -> Set.member t importTmps
              _ -> False
            values = [ b | b <- sortOn (fmap (\p -> (srcLine p, srcCol p)) . bindPos) bs
                     , bindDomain b `elem` [Value, Lazy]
                     , public (bindName b), not (picked (bindBody b)) ]
            names = nub (map bindName values)
            firstOf n = head [ b | b <- values, bindName b == n ]
        rs <- mapM (\n -> entriesFor prefix dir (firstOf n) (typeOf n Type) (typeOf n Trait)) names
        pure (concat <$> sequence rs)
      entriesFor prefix dir b ty tr = do
        let name = prefix <> bindName b
            entry s = Entry name s ty tr
            body = bindBody b
        case importOf body of
          Just (ImportLocal p) -> do
            let target = if isAbsolute p then p else dir </> p
            exists <- doesFileExist target
            tc <- if exists then canonicalizePath target else pure target
            if exists && (rootC `isPrefixOf` tc)
              then fmap (entry SLocal :) <$> go (name <> ".") tc
              else pure (Right [entry (SImport (T.pack (relTo rootC tc p)))])
          Just (ImportOther p cnames) ->
            pure (Right (entry (SImport p) : [ Entry (name <> "." <> c) SCName Nothing Nothing | c <- cnames ]))
          Nothing -> pure (Right (valueEntries name (bindParams b) body ty tr))
  go "" file
  where
    relTo rootC tc p = if rootC `isPrefixOf` tc then makeRelative rootC tc else p

public :: T.Text -> Bool
public n = not (T.null n) && not ("_" `T.isPrefixOf` n)

data ImportOf = ImportLocal FilePath | ImportOther T.Text [T.Text]

-- | The import a binding's body is (or starts a pipeline with, as in
-- import' "x.h" (...) |> ffi.opaque ...), if any
importOf :: Expr -> Maybe ImportOf
importOf e = case e of
  Import p -> Just (classify p [])
  App (App (Name "import'") (StringLit p)) opts -> Just (classify p (filterOf opts))
  BinOp "|>" l _ -> importOf l
  _ -> Nothing
  where
    classify p cnames
      | local p = ImportLocal (T.unpack p)
      | otherwise = ImportOther (dropPin p) cnames
    local p = ".mi" `T.isSuffixOf` p && not (any (`T.isPrefixOf` p) ["std/", "http://", "https://", "git+", "github:"])
    dropPin = id
    filterOf (Record _ os) = concat [ [ s | StringLit s <- xs ] | Binding { bindName = "filter", bindBody = ListLit xs } <- os ]
    filterOf _ = []

isImportExpr :: Expr -> Bool
isImportExpr e = case importOf e of
  Just _ -> True
  Nothing -> False

-- | A value binding's entries: itself, and the fields of a record literal
valueEntries :: T.Text -> [T.Text] -> Expr -> Maybe T.Text -> Maybe T.Text -> [Entry]
valueEntries name params body ty tr
  | not (null allParams) = [Entry name (SFun allParams) ty tr]
  | isUpperName name, Namespace bs <- body, Just ctors <- mapM ctor bs, not (null ctors) =
      [Entry name (SUnion ctors) ty tr]
  | Record "" bs <- body =
      let fields = [ b | b <- bs, bindDomain b `elem` [Value, Lazy], public (bindName b) ]
      in Entry name (SRecord (nub (map bindName fields))) ty tr
         : concat [ valueEntries (name <> "." <> bindName f) (bindParams f) (bindBody f) Nothing Nothing | f <- fields ]
  | otherwise = [Entry name SValue ty tr]
  where
    allParams = params ++ lams body
    lams (Lam p b) = p : lams b
    lams _ = []
    ctor b
      | bindDomain b == Value, isUpperName (bindName b) =
          case stripLams (bindBody b) of
            Record tag fs | tag == bindName b -> Just (bindName b, map bindName fs)
            _ -> Nothing
      | otherwise = Nothing
    stripLams (Lam _ b) = stripLams b
    stripLams b = b

isUpperName :: T.Text -> Bool
isUpperName n = case T.uncons n of
  Just (c, _) -> isUpper c
  Nothing -> False

-- | One line for an entry
renderEntry :: Entry -> String
renderEntry (Entry n s ty tr) = T.unpack n ++ body ++ annot "::" ty ++ annot ":~" tr
  where
    annot op = maybe "" (\t -> "  " ++ op ++ " " ++ T.unpack t)
    body = case s of
      SFun ps -> concatMap ((' ' :) . T.unpack) ps
      SValue -> ""
      SRecord fs -> " = (" ++ intercalate "; " (map T.unpack fs) ++ ")"
      SUnion cs -> " = {" ++ intercalate "; " [ unwords (map T.unpack (c : fs)) | (c, fs) <- cs ] ++ "}"
      SImport p -> " = import \"" ++ T.unpack p ++ "\""
      SLocal -> " (module)"
      SCName -> " (C)"

-- | What changed from one surface to another, in the new one's order
-- (removals first)
diffApi :: [Entry] -> [Entry] -> [Change]
diffApi old new = removed ++ concatMap changed new
  where
    oldM = Map.fromList [ (entName e, e) | e <- old ]
    newM = Map.fromList [ (entName e, e) | e <- new ]
    -- (an entry under a removed name is not reported again)
    removedNames = [ entName e | e <- old, not (Map.member (entName e) newM) ]
    under ns n = any (\p -> (p <> ".") `T.isPrefixOf` n) ns
    removed = [ Change Major n "removed" | n <- removedNames, not (under removedNames n) ]
    addedNames = [ entName e | e <- new, not (Map.member (entName e) oldM) ]
    changed e = case Map.lookup (entName e) oldM of
      Nothing
        | under addedNames (entName e) -> []
        | otherwise -> [Change Minor (entName e) "added"]
      Just o -> sigChange (entSig o) (entSig e) ++ annotChange "type" (entType o) (entType e)
                ++ annotChange "traits" (entTrait o) (entTrait e)
      where
        n = entName e
        sigChange a b | a == b = []
        sigChange (SFun ps) (SFun qs)
          | length ps == length qs = [Change Patch n ("parameters renamed: " ++ ws ps ++ " -> " ++ ws qs)]
          | otherwise = [Change Major n ("takes " ++ args qs ++ " (was " ++ args ps ++ "): " ++ ws ps ++ " -> " ++ ws qs)]
        sigChange (SRecord fs) (SRecord gs) =
          -- (the fields themselves are entries: added and removed ones are
          -- reported there)
          [ Change Patch n "fields reordered" | Set.fromList fs == Set.fromList gs ]
        sigChange (SUnion cs) (SUnion ds) =
          [ Change Major n ("constructor " ++ T.unpack c ++ " removed") | (c, _) <- cs, c `notElem` map fst ds ]
          ++ [ Change Major n ("constructor " ++ T.unpack c ++ " added (code matching on every constructor of "
                              ++ T.unpack n ++ " must handle it)") | (c, _) <- ds, c `notElem` map fst cs ]
          ++ [ Change Major n ("constructor " ++ T.unpack c ++ ": fields " ++ ws fs ++ " -> " ++ ws gs)
             | (c, fs) <- cs, Just gs <- [lookup c ds], fs /= gs ]
        sigChange (SImport a) (SImport b) = importChange a b
        sigChange a b = [Change Major n ("was " ++ kind a ++ ", now " ++ kind b)]
        importChange a b
          | (pa, Just ta) <- splitTagT a, (pb, Just tb) <- splitTagT b, pa == pb =
              [Change (if majorKey (T.unpack ta) == majorKey (T.unpack tb) then Minor else Major) n
                 ("re-exported " ++ T.unpack pa ++ " moved from " ++ T.unpack ta ++ " to " ++ T.unpack tb)]
          | otherwise = [Change Major n ("now imports " ++ show b ++ " (was " ++ show a ++ ")")]
        annotChange _ a b | a == b = []
        annotChange w Nothing (Just t) =
          [Change Minor n ("now has a " ++ w ++ " (" ++ T.unpack t ++ "): code passing other values is rejected")]
        annotChange w (Just t) Nothing = [Change Minor n (w ++ " " ++ T.unpack t ++ " removed")]
        annotChange w (Just a) (Just b) = [Change Major n (w ++ ": " ++ T.unpack a ++ " -> " ++ T.unpack b)]
        annotChange _ Nothing Nothing = []
    ws xs = if null xs then "()" else unwords (map T.unpack xs)
    args xs = case length xs of
      1 -> "1 argument"
      k -> show k ++ " arguments"
    kind s = case s of
      SFun _ -> "a function"
      SValue -> "a value"
      SRecord _ -> "a record"
      SUnion _ -> "a union type"
      SImport _ -> "an import"
      SLocal -> "a module"
      SCName -> "a C name"
    splitTagT t = case T.breakOnEnd "@" t of
      (pre, tag) | not (T.null pre), not (T.null tag) -> (T.dropEnd 1 pre, Just tag)
      _ -> (t, Nothing)

renderChange :: Change -> String
renderChange (Change b n w) = pad 6 (bumpName b) ++ T.unpack n ++ ": " ++ w
  where pad k s = s ++ replicate (k - length s) ' '

bumpName :: Bump -> String
bumpName b = case b of
  Patch -> "patch"
  Minor -> "minor"
  Major -> "major"

overallBump :: [Change] -> Bump
overallBump cs = maximum (Patch : map chBump cs)

-- | The tag of the next release after a tag, for a bump: v1.2 -> v2.0,
-- v1.3, v1.2.1 (and 0.4 -> 0.5 for a major one); Nothing for a tag that is
-- not a version.
nextVersion :: Bump -> String -> Maybe String
nextVersion b tag = case span (not . isDigit) tag of
  (prefix, rest@(_ : _))
    | all (\c -> isDigit c || c == '.') rest, Just ns <- mapM readNum (splitDots rest) ->
        Just (prefix ++ intercalate "." (map show (bump ns)))
  _ -> Nothing
  where
    readNum s | not (null s), all isDigit s = Just (read s :: Integer)
              | otherwise = Nothing
    splitDots s = case break (== '.') s of
      (a, []) -> [a]
      (a, _ : r) -> a : splitDots r
    -- (the part a bump raises: for 0.y.z, the one after the one it
    -- would be for 1.y.z)
    bump ns =
      let zero = take 1 ns == [0]
          i = (case b of { Major -> 0; Minor -> 1; Patch -> 2 }) + (if zero && b /= Patch then 1 else 0)
          i' = if zero && b == Patch then 2 else i
          padded = ns ++ replicate (max 0 (max 2 (i' + 1) - length ns)) 0
      in [ if k < i' then x else if k == i' then x + 1 else 0 | (k, x) <- zip [0 :: Int ..] padded ]

data ApiOpts = ApiOpts
  { apiTargets :: [String]       -- ^ one to show, two to compare
  , apiSince   :: Maybe String   -- ^ compare with this tag of the file's repository
  }

-- | milang api TARGET: its public names. milang api OLD NEW, or
-- milang api TARGET --since TAG: what changed, and the release that calls
-- for. A target is a file, or a package (github:owner/repo/path@tag);
-- NEW may be just @tag, for OLD's package at another tag. --since last
-- compares with the newest release tag.
cmdApi :: Bool -> ApiOpts -> IO ()
cmdApi noCache opts = case (apiTargets opts, apiSince opts) of
  ([t], Nothing) -> withTarget t $ \_ es -> mapM_ (putStrLn . renderEntry) es
  ([t], Just tag) | not (isGitSpec t) -> do
    fileAbs <- makeAbsolute t
    top <- gitTop (takeDirectory fileAbs)
    tags <- lines <$> gitOut top ["tag", "-l"]
    old <- if tag == "last"
      then case releaseTags (takeBaseName t) tags of
        (x : _) -> pure x
        [] -> die' ("the repository of " ++ t ++ " has no release tags")
      else case matchTag tag tags of
        Right x -> pure x
        Left err -> do
          -- (or any commit: HEAD, a branch, a hash)
          (code, _, _) <- readProcessWithExitCode "git" ["-C", top, "rev-parse", "--verify", "-q", tag ++ "^{commit}"] ""
          if code == ExitSuccess then pure tag else die' err
    withSystemTempDirectory "milang-api" $ \tmp -> do
      (code, _, err) <- readProcessWithExitCode "sh"
        ["-c", "git -C \"$1\" archive \"$2\" | tar -x -C \"$3\"", "sh", top, old, tmp] ""
      unless' (code == ExitSuccess) (die' ("git archive " ++ old ++ ": " ++ err))
      let oldFile = tmp </> makeRelative top fileAbs
      exists <- doesFileExist oldFile
      unless' exists (die' (makeRelative top fileAbs ++ " is not in " ++ old))
      oldApi <- apiOfFile tmp oldFile >>= either die' pure
      newApi <- apiOfFile top fileAbs >>= either die' pure
      report (t ++ " at " ++ old) (t ++ " now") (Just old) oldApi newApi
  ([_], Just _) -> die' "--since is for a file in a git repository; for a package, give both tags (milang api PKG@OLD @NEW)"
  ([a, b], Nothing) -> do
    let b' = case b of
          '@' : tag | isGitSpec a -> takeWhile (/= '@') a ++ "@" ++ tag
          _ -> b
    withTarget a $ \_ oldApi -> withTarget b' $ \_ newApi ->
      report a b' (tagOf a) oldApi newApi
  _ -> die' "give one target to list its names, or two (or one and --since TAG) to compare them"
  where
    withTarget t k
      | isGitSpec t = do
          gs <- either die' pure (parseGitSpec t)
          (root, _) <- fetchPackage noCache Nothing gs >>= either die' pure
          file <- packageEntry gs root >>= either die' pure
          apiOfFile root file >>= either die' (k t)
      | otherwise = do
          fileAbs <- makeAbsolute t
          exists <- doesFileExist fileAbs
          unless' exists (die' ("no file " ++ t))
          top <- gitTopOr (takeDirectory fileAbs)
          apiOfFile top fileAbs >>= either die' (k t)
    tagOf t = case break (== '@') t of
      (_, '@' : tag) | isGitSpec t -> Just tag
      _ -> Nothing
    report oldName newName oldTag oldApi newApi = do
      let cs = diffApi oldApi newApi
          b = overallBump cs
      putStrLn (oldName ++ " -> " ++ newName)
      if null cs then putStrLn "no change to the public names" else mapM_ (putStrLn . renderChange) cs
      putStrLn ("release: " ++ bumpName b ++ maybe "" (\t -> maybe "" (\n -> " (" ++ t ++ " -> " ++ n ++ ")") (nextVersion b t)) oldTag)
    gitTop dir = do
      (code, out, _) <- readProcessWithExitCode "git" ["-C", dir, "rev-parse", "--show-toplevel"] ""
      if code == ExitSuccess then pure (trim out) else die' (dir ++ " is not in a git repository")
    gitTopOr dir = do
      (code, out, _) <- readProcessWithExitCode "git" ["-C", dir, "rev-parse", "--show-toplevel"] ""
      pure (if code == ExitSuccess then trim out else dir)
    gitOut dir args = do
      (code, out, err) <- readProcessWithExitCode "git" (["-C", dir] ++ args) ""
      if code == ExitSuccess then pure out else die' ("git " ++ unwords args ++ ": " ++ err)
    trim = reverse . dropWhile (`elem` ("\n\r " :: String)) . reverse
    unless' c act = if c then pure () else act

die' :: String -> IO a
die' msg = hPutStrLn stderr ("error: " ++ msg) >> exitFailure
