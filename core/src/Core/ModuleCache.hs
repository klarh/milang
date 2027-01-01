{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}
-- | The module cache: a module reduced when it was loaded (with its own
-- prelude, see preReduceModule in Main), kept on disk with what reducing
-- it left in the reducer's logs and budgets (Core.Reduce's ReduceLog), so
-- that a module reduced once is not reduced again in every compilation.
--
-- Reduced code shares subexpressions (a function's body in each place it
-- is inlined, an imported module in each module importing it), far more
-- than it has distinct ones: written out whole, as plain encoding would,
-- or hashed whole, it would be many times its size. So both go by each
-- distinct node once: a file is a table of nodes, each naming the ones
-- under it by their place in the table, and a module's key is a hash of
-- its nodes' hashes. A module loaded or reduced earlier in the compilation
-- is hashed as its key says, not again. A file's table has each distinct
-- node once by what it is, not only by where it is in memory: the
-- reducer's copies of code (inlined, renamed) are equal, not the same.
module Core.ModuleCache
  ( moduleCacheLookup, moduleCacheStore, moduleCacheLimit, ModuleTable, moduleTable
  , moduleCacheKey, registerModule
  ) where

import Control.Exception (IOException, SomeException, catch, evaluate, try)
import Control.Monad (forM, when)
import Data.Binary (Binary, encode, decodeOrFail)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Base16 as B16
import qualified Data.ByteString.Lazy as BL
import qualified Crypto.Hash.SHA256 as SHA256
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (getCurrentTime)
import System.Directory
import System.FilePath ((</>), (<.>))
import System.IO (openBinaryTempFile, hClose)
import System.IO.Unsafe (unsafePerformIO)
import System.Mem.StableName (StableName, makeStableName, hashStableName, eqStableName)
import Data.Array (listArray, elems, (!))
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import GHC.Compact (compactWithSharing, getCompact)

import Core.Syntax
import Core.Reduce (ReduceLog(..), ExplainEvent(..), Short(..))

instance Binary SrcPos
instance Binary Domain
instance Binary Expr
instance Binary CType
instance Binary Binding
instance Binary Pat
instance Binary Alt
instance Binary ExplainEvent
instance Binary Short
instance Binary ReduceLog

-- | The files' format: a file of another is not read (a change of the
-- types above changes it)
formatVersion :: Int
formatVersion = 7

-- ── Nodes ────────────────────────────────────────────────────────

-- | A node's child, in a node hashed on its own: the child's hash. (No
-- builtin's name starts with a NUL.) In a file's table, a child is an
-- IntLit of its place there: every child of a node in the table is one.
childRef :: Text -> Expr
childRef t = Builtin (T.cons '\0' t)

-- | mapChildren, with an effect
traverseChildren :: Monad m => (Expr -> m Expr) -> Expr -> m Expr
traverseChildren f e = case e of
  BinOp op l r -> BinOp op <$> f l <*> f r
  App g x -> App <$> f g <*> f x
  Lam p b -> Lam p <$> f b
  Record t bs -> Record t <$> mapM onBind bs
  FieldAccess x n -> (`FieldAccess` n) <$> f x
  Namespace bs -> Namespace <$> mapM onBind bs
  Case sc alts -> Case <$> f sc <*> mapM (\(Alt p g b) -> Alt p <$> traverse f g <*> f b) alts
  Thunk x -> Thunk <$> f x
  ListLit es -> ListLit <$> mapM f es
  With x bs -> With <$> f x <*> mapM onBind bs
  Quote x -> Quote <$> f x
  Splice x -> Splice <$> f x
  _ -> pure e
  where onBind b = (\x -> b { bindBody = x }) <$> f (bindBody b)

-- | A float, in a node of a file's table: its bits, exactly (Binary's
-- Double goes by mantissa and exponent, which make no NaN again; and 0.0
-- and -0.0, equal as numbers, are not one node). (No builtin's name
-- starts with a \2.)
floatsOut :: Expr -> Expr
floatsOut e = case e of
  FloatLit d -> Builtin (T.pack ('\2' : 'f' : show (castDoubleToWord64 d)))
  SizedFloat d w -> Builtin (T.pack ('\2' : 's' : show w ++ ":" ++ show (castDoubleToWord64 d)))
  Case sc alts -> Case sc [ Alt (patOut p) g b | Alt p g b <- alts ]
  _ -> e
  where
    patOut p = case p of
      PLit l -> PLit (floatsOut l)
      PRec t fs -> PRec t [ (f, patOut q) | (f, q) <- fs ]
      PList ps rest -> PList (map patOut ps) rest
      _ -> p

floatsIn :: Expr -> Expr
floatsIn e = case e of
  Builtin t | Just ('\2', r) <- T.uncons t -> case T.unpack r of
    'f' : bits -> FloatLit (castWord64ToDouble (read bits))
    's' : rest | (w, ':' : bits) <- break (== ':') rest -> SizedFloat (castWord64ToDouble (read bits)) (read w)
    _ -> e
  Case sc alts -> Case sc [ Alt (patIn p) g b | Alt p g b <- alts ]
  _ -> e
  where
    patIn p = case p of
      PLit l -> PLit (floatsIn l)
      PRec t fs -> PRec t [ (f, patIn q) | (f, q) <- fs ]
      PList ps rest -> PList (map patIn ps) rest
      _ -> p

-- | A table of values by the node they are for (by StableName: the node
-- itself, not one equal to it)
type NodeTable a = IORef (IntMap.IntMap [(StableName Expr, a)])

lookupNode :: NodeTable a -> StableName Expr -> IO (Maybe a)
lookupNode tab sn = do
  m <- readIORef tab
  pure $ case [ v | (sn', v) <- IntMap.findWithDefault [] (hashStableName sn) m, eqStableName sn sn' ] of
    v : _ -> Just v
    [] -> Nothing

insertNode :: NodeTable a -> StableName Expr -> a -> IO ()
insertNode tab sn v = modifyIORef' tab (IntMap.insertWith (++) (hashStableName sn) [(sn, v)])

-- | The node, evaluated, and its StableName (taken of the value, as
-- another reference to it gives, not of a thunk for it)
nodeName :: Expr -> IO (Expr, StableName Expr)
nodeName e0 = do
  e <- evaluate e0
  sn <- makeStableName e
  pure (e, sn)

-- | Each distinct node once, children first: the table, and the root's
-- place. Nodes are told apart by what they are, not where they are in
-- memory (no StableName for each: the runtime goes through all of those
-- at every garbage collection, and never has fewer places for them), so a
-- node is walked once for each path to it: more than visitLimit visits,
-- and the module is not kept (Nothing).
flatten :: Expr -> IO (Maybe ([Expr], Int))
flatten root = do
  out <- newIORef []
  next <- newIORef (0 :: Int)
  visits <- newIORef (0 :: Int)
  byContent <- newIORef (Map.empty :: Map.Map Expr Int)
  let visit e0 = do
        e <- evaluate e0
        n <- readIORef visits
        if n >= visitLimit then ioError (userError "module cache: too many nodes") else writeIORef visits (n + 1)
        shallow <- floatsOut <$> traverseChildren (\c -> IntLit . fromIntegral <$> visit c) e
        same <- Map.lookup shallow <$> readIORef byContent
        case same of
          Just i -> pure i
          Nothing -> do
            i <- readIORef next
            writeIORef next (i + 1)
            modifyIORef' out (shallow :)
            modifyIORef' byContent (Map.insert shallow i)
            pure i
  r <- try (visit root)
  case r of
    Left (_ :: IOException) -> pure Nothing
    Right i -> do
      nodes <- reverse <$> readIORef out
      pure (Just (nodes, i))

-- | What flatten walks before it gives up on a module
visitLimit :: Int
visitLimit = 20000000

-- | The expression a table's nodes make: each node's children are the
-- nodes they name (shared, as they were when written)
unflatten :: [Expr] -> Int -> Maybe Expr
unflatten nodes r
  | r < 0 || r >= n || not (all ok nodes) = Nothing
  | otherwise = foldr seq () (elems arr) `seq` Just (arr ! r)
  where
    n = length nodes
    arr = listArray (0, n - 1) (map (mapChildren child . floatsIn) nodes)
    child c = case c of
      IntLit j -> arr ! fromInteger j
      _ -> c
    -- (every child a place in the table)
    ok node = all placed (exprChildren node)
    placed c = case c of
      IntLit j -> j >= 0 && j < fromIntegral n
      _ -> False

-- ── Keys ─────────────────────────────────────────────────────────

-- | The hashes of nodes hashed in this compilation, and of modules loaded
-- in it (their keys)
{-# NOINLINE hashMemo #-}
hashMemo :: NodeTable Text
hashMemo = unsafePerformIO (newIORef IntMap.empty)

hashHex :: BS.ByteString -> Text
hashHex = TE.decodeUtf8 . B16.encode . SHA256.hash

-- | A node's hash: of the node, its children as their hashes
nodeHash :: Expr -> IO Text
nodeHash e0 = do
  (e, sn) <- nodeName e0
  known <- lookupNode hashMemo sn
  case known of
    Just h -> pure h
    Nothing -> do
      shallow <- traverseChildren (\c -> childRef <$> nodeHash c) e
      let h = hashHex (BL.toStrict (encode shallow))
      insertNode hashMemo sn h
      pure h

-- | A module's key: of what else its reduction depends on (the compiler,
-- the target, the reducer's settings: header), and of the module as it is
-- given to the reducer
moduleCacheKey :: String -> Expr -> IO String
moduleCacheKey header resolved = do
  h <- nodeHash resolved
  pure (T.unpack (hashHex (BS.concat [BS8.pack header, "\0", TE.encodeUtf8 h])))

-- | A module loaded or reduced (under key): hashed, where a module
-- importing it has it, as its key says. So are its bindings' values,
-- which an importer may have without the module around them.
registerModule :: String -> Expr -> IO ()
registerModule key e0 = do
  let k = T.pack key
  (e, sn) <- nodeName e0
  let note nsn ref = insertNode hashMemo nsn ("module " <> ref)
  note sn k
  case e of
    Namespace bs -> mapM_ (\(i, b) -> do
                             (_, bsn) <- nodeName (bindBody b)
                             note bsn (k <> " " <> T.pack (show (i :: Int))))
                          (zip [0 ..] bs)
    _ -> pure ()

-- ── Files ────────────────────────────────────────────────────────

cacheDir :: IO FilePath
cacheDir = (</> "modules") <$> getXdgDirectory XdgCache "milang"

-- | What the cache may hold before its least recently used files go
moduleCacheLimit :: Integer
moduleCacheLimit = 1024 * 1024 * 1024

-- | The module reduced, and its log, if cached under key
moduleCacheLookup :: String -> IO (Maybe (ReduceLog, Expr))
moduleCacheLookup key = do
  r <- try $ do
    dir <- cacheDir
    let path = dir </> key
    bytes <- BL.readFile path
    case decodeOrFail bytes of
      Right (_, _, (v, (rl, (nodes, root)))) | v == formatVersion -> do
        case unflatten nodes root of
          Just e0 -> do
            -- (in a compact region: the garbage collector does not go
            -- through it again, as it would go through a module at every
            -- major collection of the compilation)
            e <- getCompact <$> compactWithSharing e0
            -- (used: the last to go when the cache is trimmed)
            now <- getCurrentTime
            setModificationTime path now `catch` (\(_ :: IOException) -> pure ())
            pure (Just (rl, e))
          Nothing -> pure Nothing
      _ -> pure Nothing
  pure (either (\(_ :: SomeException) -> Nothing) id r)

-- | A module's table of nodes, to store: all of it evaluated, each
-- distinct node once (as evaluating it otherwise would go by each path
-- to a node, many times its size)
type ModuleTable = ([Expr], Int)

-- | Nothing when the module is too large, as walked, to keep
moduleTable :: Expr -> IO (Maybe ModuleTable)
moduleTable = flatten

-- | Keep the module reduced (as its table), and its log, under key
-- (written whole, or not at all: a file is renamed into place)
moduleCacheStore :: String -> ReduceLog -> ModuleTable -> IO ()
moduleCacheStore key rl table = do
  _ <- try (do
    dir <- cacheDir
    createDirectoryIfMissing True dir
    -- (a file of this process's own: compilations running at once may
    -- store the same module)
    (tmp, h) <- openBinaryTempFile dir (key <.> "tmp")
    BL.hPut h (encode (formatVersion, (rl, table)))
    hClose h
    renameFile tmp (dir </> key)
    trim dir) :: IO (Either SomeException ())
  pure ()

-- | Over the limit, the least recently used files go, down to three
-- quarters of it
trim :: FilePath -> IO ()
trim dir = do
  names <- listDirectory dir
  files <- forM names $ \n -> do
    let p = dir </> n
    sz <- getFileSize p
    t <- getModificationTime p
    pure (t, sz, p)
  let total = sum [ sz | (_, sz, _) <- files ]
  when (total > moduleCacheLimit) $
    go (total - (moduleCacheLimit * 3) `div` 4) (sortOn (\(t, _, _) -> t) files)
  where
    go :: Integer -> [(a, Integer, FilePath)] -> IO ()
    go need ((_, sz, p) : rest) | need > 0 = do
      removeFile p `catch` (\(_ :: IOException) -> pure ())
      go (need - sz) rest
    go _ _ = pure ()
