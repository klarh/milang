{-# LANGUAGE ForeignFunctionInterface #-}
-- | The interpreter's time, random and directory capabilities. These call
-- the same platform code the C runtime uses (runtime/milang_sys.c, through
-- cbits/milang_prim.c), so compiled and interpreted programs agree.
module Core.Sys
  ( sysTimeNow, sysTimeMonotonic, sysSleep, sysCpuCount
  , sysRandomBytes, sysStat, sysStat2, StatInfo(..), sysReason, sysReadLink, sysMkdirs, sysListDir, sysRun
  , SysRead(..), sysSpawn, sysProcShared, sysProcWrite, sysProcRead, sysProcCloseInput, sysProcWait, sysProcKill
  ) where

import qualified Data.ByteString as BS
import Data.Int (Int64)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CDouble(..), CInt(..), CSize(..), CLLong(..))
import Foreign.Marshal.Alloc (alloca, allocaBytes, free)
import Foreign.Marshal.Array (withArray0, allocaArray, peekArray)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek)
import Data.Word (Word8)

foreign import ccall unsafe "milang_time_now" c_time_now :: IO CDouble
foreign import ccall unsafe "milang_cpu_count" c_cpu_count :: IO CInt
foreign import ccall unsafe "milang_time_monotonic" c_time_monotonic :: IO CDouble
foreign import ccall safe "milang_sleep" c_sleep :: CDouble -> IO ()
foreign import ccall unsafe "milang_random_bytes" c_random_bytes :: Ptr Word8 -> CInt -> IO CInt
foreign import ccall unsafe "milang_stat" c_stat :: CString -> Ptr Int64 -> Ptr CInt -> Ptr CDouble -> IO CInt
foreign import ccall unsafe "milang_readlink" c_readlink :: CString -> CString -> CInt -> IO CInt
foreign import ccall unsafe "milang_mkdirs" c_mkdirs :: CString -> IO CInt
foreign import ccall unsafe "milang_list_dir" c_list_dir :: CString -> Ptr CInt -> Ptr CInt -> IO CString
foreign import ccall unsafe "milang_stat2" c_stat2 :: CString -> CInt -> Ptr Int64 -> Ptr CDouble -> IO CInt
foreign import ccall unsafe "milang_reason" c_reason :: CInt -> CString -> CInt -> IO ()
foreign import ccall safe "milang_run" c_run
  :: Ptr CString -> CString -> Ptr CString -> CString -> CSize
  -> Ptr CString -> Ptr CSize -> Ptr CString -> Ptr CSize -> Ptr CInt -> Ptr CString -> IO CInt

foreign import ccall safe "milang_spawn" c_spawn
  :: Ptr CString -> CString -> Ptr CString -> CSize -> Ptr CInt -> Ptr CLLong -> Ptr CString -> IO CInt
foreign import ccall unsafe "milang_proc_shared" c_proc_shared
  :: CInt -> Ptr (Ptr Word8) -> Ptr CSize -> IO CInt
foreign import ccall safe "milang_proc_write" c_proc_write
  :: CInt -> CString -> CSize -> CDouble -> Ptr CSize -> Ptr CString -> IO CInt
foreign import ccall safe "milang_proc_read" c_proc_read
  :: CInt -> CInt -> CSize -> CDouble -> Ptr CString -> Ptr CSize -> IO CInt
foreign import ccall safe "milang_proc_close_input" c_proc_close_input :: CInt -> IO CInt
foreign import ccall safe "milang_proc_wait" c_proc_wait :: CInt -> CDouble -> Ptr CInt -> IO CInt
foreign import ccall safe "milang_proc_kill" c_proc_kill :: CInt -> IO CInt

-- | Processors online (at least 1)
sysCpuCount :: IO Int
sysCpuCount = fromIntegral <$> c_cpu_count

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

-- | What stat (following a symbolic link) or lstat tells of a path
data StatInfo = StatInfo
  { stSize :: Int64, stKind :: Int  -- ^ 1 file, 2 directory, 3 other, 4 link (not followed)
  , stLink :: Bool, stInode, stNlink, stDev, stBlocks, stMode, stUid, stGid :: Int64
  , stMtime :: Double }

-- | stat (True: follows a link) or lstat; Left why not
sysStat2 :: Bool -> BS.ByteString -> IO (Either String StatInfo)
sysStat2 follow path = BS.useAsCString path $ \cs -> allocaArray 10 $ \out -> alloca $ \pMtime -> do
  r <- c_stat2 cs (if follow then 1 else 0) out pMtime
  if r /= 0 then Left <$> sysReason (fromIntegral r) else do
    [size, kind, link, ino, nl, dev, blocks, mode, uid, gid] <- peekArray 10 out
    mtime <- peek pMtime
    pure (Right (StatInfo size (fromIntegral kind) (link /= 0) ino nl dev blocks mode uid gid (realToFrac mtime)))

-- | The text of an error code (errno's, or a Windows error's)
sysReason :: Int -> IO String
sysReason code = allocaBytes 256 $ \buf -> c_reason (fromIntegral code) buf 256 >> peekCString buf

-- | A symbolic link's target (Nothing: not a link)
sysReadLink :: BS.ByteString -> IO (Maybe BS.ByteString)
sysReadLink path = BS.useAsCString path $ \cs -> allocaBytes 4096 $ \buf -> do
  n <- c_readlink cs buf 4096
  if n < 0 then pure Nothing else Just <$> BS.packCStringLen (buf, fromIntegral n)

sysMkdirs :: BS.ByteString -> IO Bool
sysMkdirs path = BS.useAsCString path $ \cs -> (== 0) <$> c_mkdirs cs

-- | A directory's entries, sorted; Left why not
sysListDir :: BS.ByteString -> IO (Either String [BS.ByteString])
sysListDir path = BS.useAsCString path $ \cs -> alloca $ \pLen -> alloca $ \pErr -> do
  out <- c_list_dir cs pLen pErr
  if out == nullPtr then Left <$> (peek pErr >>= sysReason . fromIntegral) else do
    len <- peek pLen
    bytes <- BS.packCStringLen (out, fromIntegral len)  -- copies now, before free
    free out
    pure (Right (filter (not . BS.null) (BS.split 0 bytes)))

-- | Run a program directly (no shell): argv (program first), working
-- directory, extra "NAME=value" environment entries and standard input.
-- Right (status, stdout, stderr) once it ran, or Left why it could not start.
sysRun :: [BS.ByteString] -> Maybe BS.ByteString -> Maybe [BS.ByteString] -> BS.ByteString
       -> IO (Either String (Int, BS.ByteString, BS.ByteString))
sysRun argv cwd env input =
  withCStrings argv $ \pArgv ->
  maybeCString cwd $ \pCwd ->
  maybeCStrings env $ \pEnv ->
  BS.useAsCStringLen input $ \(pIn, inLen) ->
  alloca $ \pOut -> alloca $ \pOutLen -> alloca $ \pErr -> alloca $ \pErrLen ->
  alloca $ \pStatus -> alloca $ \pMsg -> do
    r <- c_run pArgv pCwd pEnv pIn (fromIntegral inLen) pOut pOutLen pErr pErrLen pStatus pMsg
    if r /= 0 then Left <$> (peek pMsg >>= peekCString) else do
      out <- takeBuf pOut pOutLen
      err <- takeBuf pErr pErrLen
      status <- peek pStatus
      pure (Right (fromIntegral status, out, err))
  where
    takeBuf p pl = do
      buf <- peek p
      len <- peek pl
      bytes <- BS.packCStringLen (buf, fromIntegral len)
      free buf
      pure bytes
    withCStrings ss k = go ss []
      where go [] acc = withArray0 nullPtr (reverse acc) k
            go (x:xs) acc = BS.useAsCString x $ \c -> go xs (c : acc)
    maybeCString Nothing k = k nullPtr
    maybeCString (Just s) k = BS.useAsCString s k
    maybeCStrings Nothing k = k nullPtr
    maybeCStrings (Just ss) k = withCStrings ss k

-- | Start a program that keeps running (process.spawn): argv, working
-- directory, extra environment, bytes of memory to share with it (0:
-- none). Right (id, pid), or Left why it could not.
sysSpawn :: [BS.ByteString] -> Maybe BS.ByteString -> Maybe [BS.ByteString] -> Int
         -> IO (Either String (Int, Int64))
sysSpawn argv cwd env shared =
  withCStrings argv $ \pArgv ->
  maybeCString cwd $ \pCwd ->
  maybeCStrings env $ \pEnv ->
  alloca $ \pId -> alloca $ \pPid -> alloca $ \pMsg -> do
    r <- c_spawn pArgv pCwd pEnv (fromIntegral shared) pId pPid pMsg
    if r /= 0 then Left <$> (peek pMsg >>= peekCString) else do
      i <- peek pId
      pid <- peek pPid
      pure (Right (fromIntegral i, fromIntegral pid))
  where
    withCStrings ss k = go ss []
      where go [] acc = withArray0 nullPtr (reverse acc) k
            go (x:xs) acc = BS.useAsCString x $ \c -> go xs (c : acc)
    maybeCString Nothing k = k nullPtr
    maybeCString (Just s') k = BS.useAsCString s' k
    maybeCStrings Nothing k = k nullPtr
    maybeCStrings (Just ss) k = withCStrings ss k

-- | The memory shared with a spawned program (spawn's shared), mapped until
-- we exit: Right (Just (where, bytes)), Right Nothing when it was started
-- without, Left () when there is no such program
sysProcShared :: Int -> IO (Either () (Maybe (Ptr Word8, Int)))
sysProcShared i = alloca $ \pp -> alloca $ \pn -> do
  r <- c_proc_shared (fromIntegral i) pp pn
  case r of
    0 -> do { p <- peek pp; n <- peek pn; pure (Right (Just (p, fromIntegral n))) }
    1 -> pure (Right Nothing)
    _ -> pure (Left ())

-- | Write to a spawned program's input, waiting up to the timeout
-- (negative: no limit): Right Nothing once all is written, Right (Just n)
-- on timeout after n bytes, Left why not
sysProcWrite :: Int -> BS.ByteString -> Double -> IO (Either String (Maybe Int))
sysProcWrite i bytes timeout =
  BS.useAsCStringLen bytes $ \(p, n) -> alloca $ \pWritten -> alloca $ \pMsg -> do
    r <- c_proc_write (fromIntegral i) p (fromIntegral n) (realToFrac timeout) pWritten pMsg
    case r of
      0 -> pure (Right Nothing)
      2 -> Right . Just . fromIntegral <$> peek pWritten
      _ -> Left <$> (peek pMsg >>= peekCString)

-- | What a read of a spawned program's output gave
data SysRead = SysGot BS.ByteString | SysEnd | SysTimeout | SysNoProc

-- | Read a line (True) or up to n bytes, waiting up to the timeout
-- (seconds; negative: no limit)
sysProcRead :: Int -> Bool -> Int -> Double -> IO SysRead
sysProcRead i line n timeout =
  alloca $ \pOut -> alloca $ \pLen -> do
    r <- c_proc_read (fromIntegral i) (if line then 1 else 0) (fromIntegral (max 1 n)) (realToFrac timeout) pOut pLen
    case r of
      1 -> do
        buf <- peek pOut
        len <- peek pLen
        bytes <- BS.packCStringLen (buf, fromIntegral len)
        free buf
        pure (SysGot bytes)
      0 -> pure SysEnd
      2 -> pure SysTimeout
      _ -> pure SysNoProc

sysProcCloseInput :: Int -> IO Bool
sysProcCloseInput i = (== 0) <$> c_proc_close_input (fromIntegral i)

-- | Wait for a spawned program to exit: Just (Just status), Just Nothing on
-- timeout, Nothing when there is no such program
sysProcWait :: Int -> Double -> IO (Maybe (Maybe Int))
sysProcWait i timeout = alloca $ \pStatus -> do
  r <- c_proc_wait (fromIntegral i) (realToFrac timeout) pStatus
  case r of
    1 -> Just . Just . fromIntegral <$> peek pStatus
    2 -> pure (Just Nothing)
    _ -> pure Nothing

sysProcKill :: Int -> IO Bool
sysProcKill i = (== 0) <$> c_proc_kill (fromIntegral i)
