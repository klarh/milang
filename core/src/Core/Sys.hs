{-# LANGUAGE ForeignFunctionInterface #-}
-- | The interpreter's time, random and directory capabilities. These call
-- the same platform code the C runtime uses (runtime/milang_sys.c, through
-- cbits/milang_prim.c), so compiled and interpreted programs agree.
module Core.Sys
  ( sysTimeNow, sysTimeMonotonic, sysSleep
  , sysRandomBytes, sysStat, sysMkdirs, sysListDir
  ) where

import qualified Data.ByteString as BS
import Data.Int (Int64)
import Foreign.C.String (CString)
import Foreign.C.Types (CDouble(..), CInt(..))
import Foreign.Marshal.Alloc (alloca, allocaBytes, free)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek)
import Data.Word (Word8)

foreign import ccall unsafe "milang_time_now" c_time_now :: IO CDouble
foreign import ccall unsafe "milang_time_monotonic" c_time_monotonic :: IO CDouble
foreign import ccall safe "milang_sleep" c_sleep :: CDouble -> IO ()
foreign import ccall unsafe "milang_random_bytes" c_random_bytes :: Ptr Word8 -> CInt -> IO CInt
foreign import ccall unsafe "milang_stat" c_stat :: CString -> Ptr Int64 -> Ptr CInt -> Ptr CDouble -> IO CInt
foreign import ccall unsafe "milang_mkdirs" c_mkdirs :: CString -> IO CInt
foreign import ccall unsafe "milang_list_dir" c_list_dir :: CString -> Ptr CInt -> IO CString

sysTimeNow :: IO Double
sysTimeNow = realToFrac <$> c_time_now

sysTimeMonotonic :: IO Double
sysTimeMonotonic = realToFrac <$> c_time_monotonic

sysSleep :: Double -> IO ()
sysSleep = c_sleep . realToFrac

sysRandomBytes :: Int -> IO (Maybe BS.ByteString)
sysRandomBytes n = allocaBytes (max 1 n) $ \buf -> do
  r <- c_random_bytes buf (fromIntegral n)
  if r /= 0 then pure Nothing else Just <$> BS.packCStringLen (castPtr buf, n)

-- | (size, kind: 1 file / 2 directory / 3 other, mtime)
sysStat :: BS.ByteString -> IO (Maybe (Int64, Int, Double))
sysStat path = BS.useAsCString path $ \cs ->
  alloca $ \pSize -> alloca $ \pKind -> alloca $ \pMtime -> do
    r <- c_stat cs pSize pKind pMtime
    if r /= 0 then pure Nothing else do
      size <- peek pSize
      kind <- peek pKind
      mtime <- peek pMtime
      pure (Just (size, fromIntegral kind, realToFrac mtime))

sysMkdirs :: BS.ByteString -> IO Bool
sysMkdirs path = BS.useAsCString path $ \cs -> (== 0) <$> c_mkdirs cs

sysListDir :: BS.ByteString -> IO (Maybe [BS.ByteString])
sysListDir path = BS.useAsCString path $ \cs -> alloca $ \pLen -> do
  out <- c_list_dir cs pLen
  if out == nullPtr then pure Nothing else do
    len <- peek pLen
    bytes <- BS.packCStringLen (out, fromIntegral len)  -- copies now, before free
    free out
    pure (Just (filter (not . BS.null) (BS.split 0 bytes)))
