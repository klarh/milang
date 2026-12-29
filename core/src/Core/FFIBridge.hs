{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE CPP #-}
-- | The C FFI for the interpreter.
--
-- A program's C functions are compiled, together with the C runtime and a
-- small bridge API (runtime/milang_bridge.c), into a shared library that
-- is loaded into the compiler's process.  The C function wrappers are the
-- very ones the native backend generates; values cross the boundary by
-- conversion: interpreter values become C runtime values (MiVal) when
-- passed to C, and C results are converted back.  Interpreter functions
-- passed to C (callbacks) become C closures that call back into Haskell;
-- C closures and managed pointers stay in C, held by handle.
module Core.FFIBridge (ffiHooks) where

import Control.Exception
import Control.Monad (forM, forM_)
import qualified Data.ByteString as BS
import Data.FileEmbed (embedStringFile)
import Data.Int (Int64)
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text (Text)
import Data.Word (Word64)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt(..))
import Foreign.Marshal.Alloc (free)
import Foreign.Ptr
import System.Directory (getCurrentDirectory)
import System.Exit
import System.FilePath ((</>))
import System.IO
import System.IO.Temp (createTempDirectory)
import System.Directory (getTemporaryDirectory, removeDirectoryRecursive)
#if defined(mingw32_HOST_OS)
import qualified System.Win32.DLL as Win32
#else
import System.Posix.DynamicLinker
#endif
import System.Process (readProcessWithExitCode)

import Core.Eval (FFIHooks(..), noFFI, applyValue, reportError)
import Core.NativeCodegen (ffiLibrarySource)
import Core.Syntax
import Core.Value

bridgeSource :: String
bridgeSource = $(embedStringFile "runtime/milang_bridge.c")

-- | A C runtime value (MiVal*).
type P = Ptr ()

-- ── The bridge API ──────────────────────────────────────────────────

data Bridge = Bridge
  { bInt :: Int64 -> IO P
  , bBig :: CString -> IO P
  , bSized :: Word64 -> CInt -> CInt -> IO P
  , bFloat :: Double -> IO P
  , bFloat32 :: Float -> IO P
  , bStr :: CString -> CInt -> IO P
  , bPtr :: Ptr () -> IO P
  , bRec :: CString -> CInt -> IO P
  , bRecSet :: P -> CInt -> CString -> P -> IO ()
  , bCallback :: Int64 -> IO P
  , bForce :: P -> IO P
  , bType :: P -> IO CInt
  , bGetInt :: P -> IO Int64
  , bGetFloat :: P -> IO Double
  , bGetFloat32 :: P -> IO Float
  , bStrData :: P -> IO CString
  , bStrLen :: P -> IO CInt
  , bRecTag :: P -> IO CString
  , bRecN :: P -> IO CInt
  , bRecName :: P -> CInt -> IO CString
  , bRecField :: P -> CInt -> IO P
  , bRawPtr :: P -> IO (Ptr ())
  , bPtrCType :: P -> IO CString
  , bSizedWidth :: P -> IO CInt
  , bSizedSigned :: P -> IO CInt
  , bSizedIsBig :: P -> IO CInt
  , bSizedInt :: P -> IO Int64
  , bBigStr :: P -> IO CString
  , bApply :: P -> P -> IO P
  , bFinalizeAll :: IO ()
  }

type CallFn = Int64 -> P -> IO P

foreign import ccall "dynamic" dynI64 :: FunPtr (Int64 -> IO P) -> Int64 -> IO P
foreign import ccall "dynamic" dynCStr :: FunPtr (CString -> IO P) -> CString -> IO P
foreign import ccall "dynamic" dynSized :: FunPtr (Word64 -> CInt -> CInt -> IO P) -> Word64 -> CInt -> CInt -> IO P
foreign import ccall "dynamic" dynDouble :: FunPtr (Double -> IO P) -> Double -> IO P
foreign import ccall "dynamic" dynFloat :: FunPtr (Float -> IO P) -> Float -> IO P
foreign import ccall "dynamic" dynCStrInt :: FunPtr (CString -> CInt -> IO P) -> CString -> CInt -> IO P
foreign import ccall "dynamic" dynPtrP :: FunPtr (Ptr () -> IO P) -> Ptr () -> IO P
foreign import ccall "dynamic" dynRecSet :: FunPtr (P -> CInt -> CString -> P -> IO ()) -> P -> CInt -> CString -> P -> IO ()
foreign import ccall "dynamic" dynPP :: FunPtr (P -> IO P) -> P -> IO P
foreign import ccall "dynamic" dynPInt :: FunPtr (P -> IO CInt) -> P -> IO CInt
foreign import ccall "dynamic" dynPI64 :: FunPtr (P -> IO Int64) -> P -> IO Int64
foreign import ccall "dynamic" dynPDouble :: FunPtr (P -> IO Double) -> P -> IO Double
foreign import ccall "dynamic" dynPFloat :: FunPtr (P -> IO Float) -> P -> IO Float
foreign import ccall "dynamic" dynPCStr :: FunPtr (P -> IO CString) -> P -> IO CString
foreign import ccall "dynamic" dynPIntCStr :: FunPtr (P -> CInt -> IO CString) -> P -> CInt -> IO CString
foreign import ccall "dynamic" dynPIntP :: FunPtr (P -> CInt -> IO P) -> P -> CInt -> IO P
foreign import ccall "dynamic" dynPPtr :: FunPtr (P -> IO (Ptr ())) -> P -> IO (Ptr ())
foreign import ccall "dynamic" dynPPP :: FunPtr (P -> P -> IO P) -> P -> P -> IO P
foreign import ccall "dynamic" dynVal :: FunPtr (IO P) -> IO P
foreign import ccall "dynamic" dynUnit :: FunPtr (IO ()) -> IO ()
foreign import ccall "dynamic" dynInit :: FunPtr (FunPtr CallFn -> FunPtr (IO ()) -> IO ())
                                      -> FunPtr CallFn -> FunPtr (IO ()) -> IO ()
foreign import ccall "wrapper" mkCallFn :: CallFn -> IO (FunPtr CallFn)
foreign import ccall "wrapper" mkFlush :: IO () -> IO (FunPtr (IO ()))
foreign import ccall "stdlib.h exit" c_exit :: CInt -> IO ()

-- ── Loading the library (per platform) ──────────────────────────────

#if defined(mingw32_HOST_OS)
newtype Lib = Lib (Ptr ())

libExtension :: String
libExtension = "dll"

-- | Load the library.  Windows can't delete a loaded DLL, so its directory
-- is left in the temporary directory.
loadLib :: FilePath -> FilePath -> IO Lib
loadLib _dir path = Lib <$> Win32.loadLibrary path

libSym :: Lib -> String -> IO (FunPtr a)
libSym (Lib h) name = castPtrToFunPtr <$> Win32.getProcAddress h name
#else
newtype Lib = Lib DL

libExtension :: String
libExtension = "so"

-- | Load the library, then remove its directory (the loaded library stays
-- mapped after its file is gone).
loadLib :: FilePath -> FilePath -> IO Lib
loadLib dir path = do
  dl <- dlopen path [RTLD_NOW, RTLD_LOCAL]
  removeDirectoryRecursive dir
  pure (Lib dl)

libSym :: Lib -> String -> IO (FunPtr a)
libSym (Lib dl) = dlsym dl
#endif

loadBridge :: Lib -> IO Bridge
loadBridge dl = do
  let sym :: String -> IO (FunPtr a)
      sym = libSym dl
  Bridge <$> (dynI64 <$> sym "br_int") <*> (dynCStr <$> sym "br_big")
         <*> (dynSized <$> sym "br_sized") <*> (dynDouble <$> sym "br_float")
         <*> (dynFloat <$> sym "br_float32") <*> (dynCStrInt <$> sym "br_str")
         <*> (dynPtrP <$> sym "br_ptr") <*> (dynCStrInt <$> sym "br_rec")
         <*> (dynRecSet <$> sym "br_rec_set") <*> (dynI64 <$> sym "br_callback")
         <*> (dynPP <$> sym "br_force") <*> (dynPInt <$> sym "br_type")
         <*> (dynPI64 <$> sym "br_get_int") <*> (dynPDouble <$> sym "br_get_float")
         <*> (dynPFloat <$> sym "br_get_float32") <*> (dynPCStr <$> sym "br_str_data")
         <*> (dynPInt <$> sym "br_str_len") <*> (dynPCStr <$> sym "br_rec_tag")
         <*> (dynPInt <$> sym "br_rec_n") <*> (dynPIntCStr <$> sym "br_rec_name")
         <*> (dynPIntP <$> sym "br_rec_field")
         <*> (dynPPtr <$> sym "br_raw_ptr") <*> (dynPCStr <$> sym "br_ptr_ctype")
         <*> (dynPInt <$> sym "br_sized_width")
         <*> (dynPInt <$> sym "br_sized_signed") <*> (dynPInt <$> sym "br_sized_isbig")
         <*> (dynPI64 <$> sym "br_sized_int") <*> (dynPCStr <$> sym "br_big_str")
         <*> (dynPPP <$> sym "br_apply")
         <*> (dynUnit <$> sym "br_finalize_all")

-- ── Loading a program's C functions ─────────────────────────────────

-- | The FFI for a program: compile and load its C functions (if it has any).
-- The arguments are the C compiler and the program's include, source and
-- library flags.
ffiHooks :: String -> [String] -> Expr -> IO FFIHooks
ffiHooks cc args prog = case Map.toList (Map.fromList [(key e, e) | e <- cfunctions prog]) of
  [] -> pure noFFI
  entries0 -> do
    cwd <- getCurrentDirectory
    tmp <- getTemporaryDirectory
    dir <- createTempDirectory tmp "milang-ffi"
    let cFile = dir </> "ffi.c"
        lib = dir </> ("libmilangffi." ++ libExtension)
        -- Every function of an imported header is compiled in, and a header
        -- can declare a function no library defines (MinGW's stdlib.h
        -- declares ultoa): the linker names those, and the library is
        -- compiled again without them.
        build :: Int -> [(Text, Expr)] -> IO [(Text, Expr)]
        build tries entries = do
          src <- ffiLibrarySource bridgeSource (map snd entries)
          BS.writeFile cFile (TE.encodeUtf8 (T.pack src))
          (ec, _, err) <- readProcessWithExitCode cc
            (["-shared", "-fPIC", "-O1", "-w", "-o", lib, cFile, "-I" ++ cwd] ++ args) ""
          let missing = undefinedRefs err
              kept = filter (\(_, e) -> cfunName e `notElem` missing) entries
          case ec of
            ExitSuccess -> pure entries
            ExitFailure n
              | tries > 0 && length kept < length entries -> build (tries - 1) kept
              | otherwise -> do
                  hPutStrLn stderr ("error: C compilation failed (" ++ cc ++ " exit " ++ show n ++ ")")
                  hPutStrLn stderr err
                  removeDirectoryRecursive dir
                  exitFailure
    entries <- build (3 :: Int) entries0
    let cfs = map snd entries
    dl <- loadLib dir lib
    b <- loadBridge dl
    callbacks <- newIORef (0, IntMap.empty)
    let conv = Conv b callbacks
    callFp <- mkCallFn (callbackEntry conv)
    flushFp <- mkFlush (hFlush stdout)
    initFn <- libSym dl "br_init"
    dynInit initFn callFp flushFp
    valueFns <- forM [0 .. length cfs - 1] $ \k -> dynVal <$> libSym dl ("mi_ffi_value_" ++ show k)
    let index = Map.fromList (zip (map fst entries) valueFns)
    gc <- libSym dl "br_gc_manage" >>= dynVal >>= cToValue conv
    pure FFIHooks
      { ffiFunction = \e -> case Map.lookup (key e) index of
          Just mk -> Just <$> (mk >>= cToValue conv)
          Nothing
            -- (left out of the library: an error only when it is called)
            | Map.member (key e) (Map.fromList entries0) -> pure $ Just $ VFun (cfunName e) (\_ ->
                throwIO (MiError ("C function " <> cfunName e <> " is declared, but no library defines it"))) Nothing
            | otherwise -> pure Nothing
      , ffiGcManage = Just gc
      , ffiFinish = hFlush stdout >> bFinalizeAll b
      }
  where
    key e = T.pack (show e)
    cfunName e = case e of
      CFunction _ n _ _ _ -> n
      _ -> ""

-- | The symbols a GNU linker reports as undefined ("undefined reference to
-- `name'", or 'name' in newer versions).
undefinedRefs :: String -> [Text]
undefinedRefs err =
  [ T.takeWhile (/= '\'') (T.dropWhile (`elem` ("`'" :: String)) piece)
  | piece <- drop 1 (T.splitOn "undefined reference to " (T.pack err)) ]

-- | Every C function in a program.
cfunctions :: Expr -> [Expr]
cfunctions = go
  where
    go e = case e of
      CFunction {} -> [e]
      BinOp _ a c -> go a ++ go c
      App a c -> go a ++ go c
      Lam _ a -> go a
      Record _ bs -> concatMap (go . bindBody) bs
      FieldAccess a _ -> go a
      Namespace bs -> concatMap (go . bindBody) bs
      Case s alts -> go s ++ concatMap (\(Alt _ g a) -> maybe [] go g ++ go a) alts
      Thunk a -> go a
      ListLit es -> concatMap go es
      With a bs -> go a ++ concatMap (go . bindBody) bs
      Quote a -> go a
      Splice a -> go a
      _ -> []

-- ── Value conversion ────────────────────────────────────────────────

-- | The bridge, and the interpreter functions handed to C (by id).
data Conv = Conv Bridge (IORef (Int, IntMap.IntMap Value))

-- | A C value as an interpreter value.
cToValue :: Conv -> P -> IO Value
cToValue conv@(Conv b _) p0 = do
  p <- bForce b p0
  t <- bType b p
  case t of
    0 -> VInt . fromIntegral <$> bGetInt b p
    1 -> VFloat <$> bGetFloat b p
    2 -> VFloat32 <$> bGetFloat32 b p
    3 -> do
      d <- bStrData b p
      n <- bStrLen b p
      VStr <$> BS.packCStringLen (d, fromIntegral n)
    4 -> do
      tag <- bRecTag b p >>= peekText
      n <- bRecN b p
      fs <- forM [0 .. n - 1] $ \i -> do
        name <- bRecName b p i >>= peekText
        v <- bRecField b p i >>= cToValue conv
        pure (name, v)
      pure (VRec tag fs)
    -- pointers stay in C, held by handle: their C type goes with them
    7 -> held "ptr:" p
    8 -> held "managed:" p
    9 -> do
      w <- bSizedWidth b p
      s <- bSizedSigned b p
      big <- bSizedIsBig b p
      n <- if big /= 0
        then bracket (bBigStr b p) free (fmap read . peekCString)
        else fromIntegral <$> bSizedInt b p
      pure (if w == 0 then VInt n else wrapSized (fromIntegral w) (s /= 0) n)
    _ -> pure (VCFun p (applyC conv p))   -- closures
  where
    held kind p = do
      t <- bPtrCType b p >>= peekText
      VExt (kind <> t) p <$> bRawPtr b p

applyC :: Conv -> P -> Value -> IO Value
applyC conv@(Conv b _) f x = do
  xp <- valueToC conv x
  hFlush stdout
  bApply b f xp >>= cToValue conv

-- | An interpreter value as a C value.
valueToC :: Conv -> Value -> IO P
valueToC conv@(Conv b cbs) v0 = do
  v <- forceV v0
  case v of
    VInt n
      | n >= -9223372036854775808 && n <= 9223372036854775807 -> bInt b (fromIntegral n)
      | otherwise -> withText (T.pack (show n)) (bBig b)
    VSized w s n -> bSized b (fromIntegral (n `mod` 18446744073709551616)) (fromIntegral w) (if s then 1 else 0)
    VFloat d -> bFloat b d
    VFloat32 f -> bFloat32 b f
    VStr s -> BS.useAsCStringLen s $ \(c, n) -> bStr b c (fromIntegral n)
    VRec tag fs -> do
      r <- withText tag $ \c -> bRec b c (fromIntegral (length fs))
      forM_ (zip [0 ..] fs) $ \(i, (name, fv)) -> do
        fp <- valueToC conv fv
        withText name $ \c -> bRecSet b r i c fp
      pure r
    VPtr p -> bPtr b p
    VExt _ h _ -> pure h
    VCFun h _ -> pure h
    _ -> do   -- a function: a C closure that calls back here
      (next, m) <- readIORef cbs
      writeIORef cbs (next + 1, IntMap.insert next v m)
      bCallback b (fromIntegral next)

-- | C calling an interpreter function.  Errors end the program here, as
-- they would in C (the C stack can't be unwound by a Haskell exception).
callbackEntry :: Conv -> CallFn
callbackEntry conv@(Conv b cbs) i argp = handle stop $ do
  (_, m) <- readIORef cbs
  arg <- cToValue conv argp
  r <- applyValue (m IntMap.! fromIntegral i) arg
  valueToC conv r
  where
    stop (e :: SomeException) = do
      hFlush stdout
      case fromException e of
        Just ExitSuccess -> bFinalizeAll b >> c_exit 0
        Just (ExitFailure n) -> bFinalizeAll b >> c_exit (fromIntegral n)
        Nothing -> reportError e >> hFlush stderr >> c_exit 1
      pure nullPtr

peekText :: CString -> IO Text
peekText c = TE.decodeUtf8 <$> BS.packCString c

withText :: Text -> (CString -> IO a) -> IO a
withText t = BS.useAsCString (TE.encodeUtf8 t)
