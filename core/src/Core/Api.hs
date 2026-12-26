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
-- (The three numbers always mean major.minor.patch, 0.y.z too.)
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
  , ApiEnv(..)
  , Uses(..)
  , usesOfFile
  , cmdApi
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Char (isDigit, isUpper)
import Data.IORef
import Control.Monad (when)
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
import Core.Package (isGitSpec, parseGitSpec, fetchPackage, packageEntry, majorKey, matchTag, releaseTags, versionKey)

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
    bump ns =
      let i = case b of { Major -> 0; Minor -> 1; Patch -> 2 }
          padded = ns ++ replicate (max 0 (max 2 (i + 1) - length ns)) 0
      in [ if k < i then x else if k == i then x + 1 else 0 | (k, x) <- zip [0 :: Int ..] padded ]

data ApiOpts = ApiOpts
  { apiTargets :: [String]       -- ^ one to show, two to compare
  , apiSince   :: Maybe String   -- ^ compare with this tag of the file's repository
  , apiUses    :: Bool           -- ^ what of the compiler it uses, instead
  , apiFeatures :: Bool          -- ^ list this compiler's features
  }

-- | What milang api knows of compilers: this one's features and version,
-- and the features of each release ([(version, features)])
data ApiEnv = ApiEnv
  { aeFeatures :: [T.Text]
  , aeVersion  :: String
  , aeReleases :: [(String, Set.Set T.Text)]
  }

-- | What of the compiler a package uses: the features it cannot do
-- without, those it uses only when they are there (behind compiles or
-- has), and the versions it asks for itself (compat.atLeast "0.2")
data Uses = Uses
  { usesRequired :: Set.Set T.Text
  , usesOptional :: Set.Set T.Text
  , usesAtLeast  :: [String]
  } deriving (Show)

-- | The compiler features a module (and the modules of its package it
-- imports) uses. A feature is a builtin or prelude name (toFloat), an ffi
-- function (ffi.accessor), a world capability (world.fs.read.link) or a
-- std module's name (std/list.take). A use is optional in what a
-- compiles #(...) tests and in the branch an if takes when such a test
-- (or a has "feature") holds.
usesOfFile :: [T.Text] -> FilePath -> FilePath -> IO (Either String Uses)
usesOfFile features root file = do
  rootC <- canonicalizePath root
  seen <- newIORef Set.empty
  let go f = do
        fc <- canonicalizePath f
        visited <- readIORef seen
        if Set.member fc visited then pure (Right []) else do
          modifyIORef seen (Set.insert fc)
          src <- TIO.readFile fc
          case parseProgram fc src of
            Left err -> pure (Left (errorBundlePretty err))
            Right prog -> do
              let bs = case prog of { Namespace xs -> xs; _ -> [] }
                  locals = [ p | b <- bs, Just (ImportLocal p) <- [importOf (bindBody b)] ]
                  here = moduleUses bs
              rest <- mapM (\p -> do
                         let target = if isAbsolute p then p else takeDirectory fc </> p
                         ok <- doesFileExist target
                         tc <- if ok then canonicalizePath target else pure target
                         if ok && rootC `isPrefixOf` tc then go tc else pure (Right [])) locals
              pure (concat . (here :) <$> sequence rest)
  r <- go file
  pure $ fmap summarize r
  where
    featureSet = Set.fromList features
    summarize us =
      let named = [ (n', opt) | (n, opt) <- us, Just n' <- [asFeature n] ]
          req = Set.fromList [ n | (n, False) <- named ]
          opt = Set.fromList [ n | (n, True) <- named ] `Set.difference` req
      in Uses req opt (nub [ T.unpack (T.drop (T.length atLeastMark) n) | (n, _) <- us, atLeastMark `T.isPrefixOf` n ])
    -- a use as the feature it is: a world chain as the capability it
    -- reaches (world.io.println "x" uses world.io.println), names this
    -- compiler does not have kept if they look like the compiler's
    -- (world.*, std/*, ffi.*), dropped otherwise (they are the package's)
    asFeature n
      | atLeastMark `T.isPrefixOf` n = Nothing
      | Set.member n featureSet = Just n
      | "world." `T.isPrefixOf` n =
          case [ f | f <- features, "world." `T.isPrefixOf` f, f == n || (f <> ".") `T.isPrefixOf` n ] of
            (f : _) -> Just f
            [] | any ((n <> ".") `T.isPrefixOf`) features -> Nothing   -- (a part of the world: world.io)
               | otherwise -> Just n
      | any (`T.isPrefixOf` n) ["std/", "ffi."] = Just n
      | otherwise = Nothing

atLeastMark :: T.Text
atLeastMark = "\0atLeast "

-- | The uses in one module's bindings: (name, optional)
moduleUses :: [Binding] -> [(T.Text, Bool)]
moduleUses bs =
  let top = Set.fromList [ bindName b | b <- bs, bindDomain b `elem` [Value, Lazy] ]
      -- names bound to a std module: x = import "std/list", and the
      -- _destruct_ ones {take} = import "std/list" makes
      aliases = Map.fromList [ (bindName b, p) | b <- bs, Import p <- [bindBody b], "std/" `T.isPrefixOf` p ]
      bound = Set.difference top (Map.keysSet aliases)
      -- world and ffi are the compiler's, unless the module binds the
      -- name itself (ffi = import' "x_ffi.h" ...)
      special = [ r | r <- ["world", "ffi"], not (Set.member r top) ]
  in concat [ exprUses aliases special (Set.union bound (Set.fromList (bindParams b))) False (bindBody b)
            | b <- bs, bindDomain b `elem` [Value, Lazy] ]

exprUses :: Map.Map T.Text T.Text -> [T.Text] -> Set.Set T.Text -> Bool -> Expr -> [(T.Text, Bool)]
exprUses aliases special = go
  where
    go bound opt e = case e of
      Name n | Set.member n bound -> []
             | otherwise -> [(n, opt)]
      -- compiles #(x): what x uses is tested for, not needed
      App (Name "compiles") q | not (Set.member "compiles" bound) -> go bound True q
      -- if (a test for a feature) a b: a uses it only when it is there
      App (App (App (Name "if") c) t) f | not (Set.member "if" bound), isTest bound c ->
        go bound True c ++ go bound True t ++ go bound opt f
      -- compat's require [feature "x", atLeast "0.2", ...]: what it
      -- requires; elsewhere (a test of (atLeast "0.2").ok, has "x") they
      -- are tests, of what is used only when there
      App fn arg | Just "require" <- calleeName fn -> go bound opt fn ++ required bound opt arg
      App fn (StringLit lit) | Just w <- calleeName fn, w `elem` ["has", "feature", "atLeast"] ->
        go bound opt fn ++ [ (lit, True) | w /= "atLeast" ]
      FieldAccess _ _ | Just (Name r, path) <- chain e -> rooted bound opt r path
      Lam p b -> go (Set.insert (lamName p) bound) opt b
      Case sc alts -> go bound opt sc ++ concat
        [ maybe [] (go b' opt) g ++ go b' opt body
        | Alt p g body <- alts, let b' = Set.union bound (patVarsOf p) ]
      With body bs -> block bound opt bs body
      Namespace bs -> block bound opt bs (IntLit 0)
      Record _ bs -> concat [ go (Set.union bound (Set.fromList (bindParams b))) opt (bindBody b) | b <- bs ]
      _ -> concatMap (go bound opt) (exprChildren e)
    required bound opt arg = case arg of
      ListLit rs -> concatMap (required bound opt) rs
      App fn (StringLit lit) | Just "feature" <- calleeName fn -> go bound opt fn ++ [(lit, opt)]
                             | Just "atLeast" <- calleeName fn -> go bound opt fn ++ [(atLeastMark <> lit, opt)]
      App fn (ListLit rs) | Just "anyOf" <- calleeName fn -> go bound opt fn ++ concatMap (go bound True) rs
      _ -> go bound opt arg
    block bound opt bs body =
      let bound' = Set.union bound (Set.fromList (map bindName bs))
          -- (a name for a part of the world, pr = world.process: pr.spawn
          -- is world.process.spawn)
          worldNames = [ (bindName b, p) | b <- bs, null (bindParams b)
                       , Just p <- [worldPath bound (bindBody b)] ]
          go' = if null worldNames then go else
                  exprUses (Map.union (Map.fromList [ (n, T.intercalate "." ("world" : p)) | (n, p) <- worldNames ]) aliases)
                           special
          bound'' = foldr Set.delete bound' (map fst worldNames)
      in go' bound'' opt body ++ concat [ go' (Set.union bound'' (Set.fromList (bindParams b))) opt (bindBody b) | b <- bs ]
    -- (world by that name, also as a parameter, as rooted takes it)
    worldPath _ ex = case ex of
      Name "world" | "world" `elem` special -> Just []
      FieldAccess _ _ | Just (Name "world", path) <- chain ex, "world" `elem` special -> Just path
      _ -> Nothing
    rooted bound opt r path
      -- (world and ffi by those names, also as parameters: main world,
      -- an annotate hook's ffi)
      | r == "world", r `elem` special = [("world." <> T.intercalate "." path, opt)]
      | r == "ffi", r `elem` special = [("ffi." <> head path, opt)]
      | Set.member r bound = []
      | Just m <- Map.lookup r aliases, "world." `T.isPrefixOf` m || m == "world" = [(m <> "." <> T.intercalate "." path, opt)]
      | Just m <- Map.lookup r aliases = [(m <> "." <> head path, opt)]
      | otherwise = [(r, opt)]
    chain ex = case ex of
      FieldAccess inner f -> Just (down inner [f])
      _ -> Nothing
      where down (FieldAccess i f) acc = down i (f : acc)
            down root acc = (root, acc)
    calleeName fn = case fn of
      Name n -> Just n
      FieldAccess _ n -> Just n
      _ -> Nothing
    isTest bound c = any (\x -> case x of
        App (Name "compiles") _ -> not (Set.member "compiles" bound)
        App fn (StringLit _) -> calleeName fn == Just "has"
        _ -> False) (subExprs c)
    subExprs x = x : concatMap subExprs (exprChildren x)
    lamName p = maybe p id (T.stripPrefix "#" p)
    patVarsOf p = case p of
      PVar v -> Set.singleton v
      PRec _ fs -> Set.unions [ patVarsOf q | (_, q) <- fs ]
      PList ps r -> Set.unions (map patVarsOf ps) `Set.union` maybe Set.empty Set.singleton r
      _ -> Set.empty

-- | milang api --features --since last (or a release, 0.1.1): what this
-- compiler has that the release did not (minor) or lost (major), and the
-- release that calls for. A release's features are core/features/V.txt.
featuresSince :: ApiEnv -> String -> IO ()
featuresSince env since = do
  let releases = sortOn (versionKey . fst) (aeReleases env)
      wanted = dropWhile (== 'v') since
  (v, old) <- case (wanted, releases) of
    ("last", []) -> die' "no release's features are known (core/features)"
    ("last", _) -> pure (last releases)
    _ -> maybe (die' ("no features for release " ++ wanted ++ " (core/features/" ++ wanted ++ ".txt)"))
               (\fs -> pure (wanted, fs)) (lookup wanted releases)
  let now = Set.fromList (aeFeatures env)
      added = Set.toList (Set.difference now old)
      removed = Set.toList (Set.difference old now)
      b | not (null removed) = Major
        | not (null added) = Minor
        | otherwise = Patch
  putStrLn ("features since " ++ v ++ ":")
  mapM_ (\f -> putStrLn ("  removed " ++ T.unpack f)) removed
  mapM_ (\f -> putStrLn ("  added   " ++ T.unpack f)) added
  when (null added && null removed) $ putStrLn "  no change"
  putStrLn ("release: " ++ bumpName b ++ maybe "" (\n -> " (v" ++ v ++ " -> " ++ n ++ ")") (nextVersion b ("v" ++ v)))

-- | milang api TARGET: its public names. milang api OLD NEW, or
-- milang api TARGET --since TAG: what changed, and the release that calls
-- for. A target is a file, or a package (github:owner/repo/path@tag);
-- NEW may be just @tag, for OLD's package at another tag. --since last
-- compares with the newest release tag.
cmdApi :: Bool -> ApiEnv -> ApiOpts -> IO ()
cmdApi _ env opts | apiFeatures opts = case apiSince opts of
  Nothing -> mapM_ (putStrLn . T.unpack) (aeFeatures env)
  Just since -> featuresSince env since
cmdApi noCache env opts | apiUses opts = case apiTargets opts of
  [t] -> withTargetFile noCache t $ \root file -> do
    us <- usesOfFile (aeFeatures env) root file >>= either die' pure
    let req = usesRequired us
        list title xs = unless' (Set.null xs) $ do
          putStrLn title
          mapM_ (putStrLn . ("  " ++) . T.unpack) (Set.toList xs)
    list "uses:" req
    list "uses when there (behind compiles or has):" (usesOptional us)
    putStrLn ("needs: " ++ minimumCompiler env us)
  _ -> die' "--uses takes one target"
cmdApi noCache _ opts = case (apiTargets opts, apiSince opts) of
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
    withTarget t k = withTargetFile noCache t $ \root file -> apiOfFile root file >>= either die' (k t)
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

-- | A target's root (its package, or the git repository of a file) and file
withTargetFile :: Bool -> String -> (FilePath -> FilePath -> IO a) -> IO a
withTargetFile noCache t k
  | isGitSpec t = do
      gs <- either die' pure (parseGitSpec t)
      (root, _) <- fetchPackage noCache Nothing gs >>= either die' pure
      file <- packageEntry gs root >>= either die' pure
      k root file
  | otherwise = do
      fileAbs <- makeAbsolute t
      exists <- doesFileExist fileAbs
      if exists then pure () else die' ("no file " ++ t)
      (code, out, _) <- readProcessWithExitCode "git" ["-C", takeDirectory fileAbs, "rev-parse", "--show-toplevel"] ""
      let top = if code == ExitSuccess then reverse (dropWhile (`elem` ("\n\r " :: String)) (reverse out)) else takeDirectory fileAbs
      k top fileAbs

-- | The oldest release that has every feature a package needs (and is at
-- least the versions it asks for), or what it needs that no release has
minimumCompiler :: ApiEnv -> Uses -> String
minimumCompiler env us =
  let releases = sortOn (versionKey . fst) (aeReleases env)
      asked = [ v | v <- usesAtLeast us ]
      atLeastAsked (v, _) = all (\a -> versionKey v >= versionKey a) asked
      fits (_, fs) = usesRequired us `Set.isSubsetOf` fs
      current = Set.fromList (aeFeatures env)
      notInRelease = case reverse releases of
        ((_, fs) : _) -> Set.difference (usesRequired us) fs
        [] -> usesRequired us
  in case [ r | r <- releases, fits r, atLeastAsked r ] of
       ((v, _) : _) -> "milang " ++ v ++ " or newer"
       [] | not (usesRequired us `Set.isSubsetOf` current) ->
              "features no milang has: " ++ intercalate ", " (map T.unpack (Set.toList (Set.difference (usesRequired us) current)))
          | null releases -> "this milang (" ++ aeVersion env ++ "); there are no releases to compare with"
          | otherwise ->
              "a milang newer than " ++ fst (last releases)
              ++ (if Set.null notInRelease then " (it asks for " ++ intercalate ", " asked ++ ")"
                  else " (this one, " ++ aeVersion env ++ ", has what no release has yet: "
                       ++ intercalate ", " (map T.unpack (Set.toList notInRelease)) ++ ")")

unless' :: Bool -> IO () -> IO ()
unless' c act = if c then pure () else act

die' :: String -> IO a
die' msg = hPutStrLn stderr ("error: " ++ msg) >> exitFailure
