{-# LANGUAGE OverloadedStrings #-}
module Core.Remote
  ( fetchRemote
  , hashFile
  , hashBytes
  , isURL
  , urlDirName
  , resolveURL
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Base16 as B16
import qualified Crypto.Hash.SHA256 as SHA256
import System.Directory (createDirectoryIfMissing, doesFileExist, getXdgDirectory, XdgDirectory(..), removeFile)
import Control.Monad (when)
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import System.Exit (ExitCode(..))
import Data.List (isPrefixOf, intercalate)

-- | Check if a path looks like a URL
isURL :: String -> Bool
isURL s = "https://" `isPrefixOf` s || "http://" `isPrefixOf` s

-- | Get the "directory" part of a URL (everything up to the last /)
urlDirName :: String -> String
urlDirName url =
  let parts = wordsBy (== '/') url
  in if length parts <= 3
     then url
     else intercalate "/" (init parts)

-- | Resolve a relative path against a URL base directory
resolveURL :: String -> String -> String
resolveURL base rel
  | isURL rel = rel
  | "//" `isPrefixOf` rel = takeWhile (/= ':') base ++ ":" ++ rel  -- same scheme, another host
  | "/" `isPrefixOf` rel  = normalizeURL (urlOrigin base ++ rel)    -- from the site root
  | otherwise = normalizeURL (base ++ "/" ++ rel)

-- | The scheme and host of a URL, e.g. "https://example.com"
urlOrigin :: String -> String
urlOrigin url = intercalate "/" (take 3 (wordsBy (== '/') url))

normalizeURL :: String -> String
normalizeURL url =
  let allParts = wordsBy (== '/') url
      (prefix, pathParts) = splitAt 3 allParts
      normalized = collapse [] pathParts
  in intercalate "/" (prefix ++ normalized)
  where
    collapse acc [] = reverse acc
    collapse acc (".":rest) = collapse acc rest
    collapse [] ("..":rest) = collapse [] rest
    collapse (_:acc) ("..":rest) = collapse acc rest
    collapse acc (x:rest) = collapse (x:acc) rest

-- | SHA-256 hash of a file as lowercase hex string
hashFile :: FilePath -> IO String
hashFile path = do
  contents <- BS.readFile path
  pure $ BS8.unpack $ B16.encode $ SHA256.hash contents

-- | SHA-256 hash of raw bytes as lowercase hex string
hashBytes :: BS.ByteString -> String
hashBytes = BS8.unpack . B16.encode . SHA256.hash

-- | Fetch a URL, cache locally under ~/.cache/milang/<sha256-of-url>/<basename>
-- When noCache is True, always re-download even if cached.
fetchRemote :: Bool -> String -> IO (Either String FilePath)
fetchRemote noCache url = do
  cacheDir <- getXdgDirectory XdgCache "milang"
  let urlHash = BS8.unpack $ B16.encode $ SHA256.hash $ BS8.pack url
      cacheEntry = cacheDir </> urlHash
      baseName = urlBaseName url
      cachedFile = cacheEntry </> baseName
  createDirectoryIfMissing True cacheEntry
  exists <- if noCache then pure False else doesFileExist cachedFile
  if exists
    then pure $ Right cachedFile
    else do
      -- (a server's passing trouble, a 503 say, is tried again: 4 times,
      -- waiting 1, 2, 4 and 8 seconds, curl's own backoff)
      (ec, _, cerr) <- readProcessWithExitCode
        "curl" ["-fsSL", "--retry", "4", "-o", cachedFile, "--", url] ""
      case ec of
        ExitSuccess   -> pure $ Right cachedFile
        ExitFailure c -> do
          -- (nothing half-fetched stays, to be taken for the module later)
          partial <- doesFileExist cachedFile
          when partial $ removeFile cachedFile
          pure $ Left $ "Failed to fetch " ++ url ++ " (curl exit " ++ show c ++ ")\n" ++ cerr

urlBaseName :: String -> String
urlBaseName url =
  let parts = wordsBy (== '/') url
      name  = if null parts then "module.mi" else last parts
  in if null name then "module.mi" else name

wordsBy :: (Char -> Bool) -> String -> [String]
wordsBy _ [] = []
wordsBy p s  = let (w, rest) = break p s
               in w : case rest of
                        []     -> []
                        (_:rs) -> wordsBy p rs
