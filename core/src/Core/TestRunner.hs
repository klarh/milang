-- | milang test: find a project's tests and run them, several at a time.
--
-- A test is a file named test_*.mi, or any NAME.mi with a NAME.expected or
-- NAME.mi.errors next to it. A test passes when
--
--   * the program exits 0 and prints no line starting with FAIL (the
--     convention of milang-bits' testing module: PASS / FAIL lines), and
--     its output is NAME.expected exactly when that file exists; or
--   * with NAME.mi.errors: each line of that file (other than blank lines
--     and # comments) appears in what the program printed to stderr.
--
-- stdin is empty: a program that reads it sees end-of-input.
--
-- Each test runs as `milang run [--interpret] FILE` (this executable), with
-- its output in temporary files; the runner polls for exits, so tests run
-- side by side without a threaded runtime.
module Core.TestRunner (TestOpts(..), cmdTest) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (forM, forM_, unless, when)
import Data.Char (isSpace)
import Data.IORef
import Data.List (isPrefixOf, isSuffixOf, sort)
import qualified Data.ByteString.Char8 as BS
import System.Directory
import System.Environment (getExecutablePath)
import System.Exit
import System.FilePath
import System.IO
import System.IO.Temp (createTempDirectory)
import System.Process
import System.Info (os)
import Data.Time.Clock (getCurrentTime, diffUTCTime, UTCTime)

data TestOpts = TestOpts
  { testPaths     :: [FilePath]
  , testInterpret :: Bool
  , testJobs      :: Int
  , testTimeout   :: Int        -- seconds per test
  , testExclude   :: [String]   -- directory names to skip
  , testVerbose   :: Bool
  , testGlobal    :: [String]   -- global options to pass on (--cc, --no-ffi, ...)
  }

data Outcome = Passed | Failed String
  deriving Eq

data Running = Running
  { rFile    :: FilePath
  , rHandle  :: ProcessHandle
  , rOut     :: FilePath
  , rErr     :: FilePath
  , rStarted :: UTCTime
  }

cmdTest :: TestOpts -> IO ()
cmdTest opts = do
  let roots = if null (testPaths opts) then ["."] else testPaths opts
  found <- concat <$> mapM (findTests (testExclude opts)) roots
  let tests = sort found
  when (null tests) $ do
    hPutStrLn stderr "milang test: no tests found (test_*.mi, or NAME.mi with NAME.expected / NAME.mi.errors)"
    exitFailure
  self <- getExecutablePath
  tmp <- getTemporaryDirectory
  start <- getCurrentTime
  results <- bracket (createTempDirectory tmp "milang-test") removeDirectoryRecursive $ \dir ->
    runAll opts self dir tests
  end <- getCurrentTime
  let failed = [(f, why) | (f, Failed why) <- results]
      secs = realToFrac (diffUTCTime end start) :: Double
  unless (null failed) $ do
    hPutStrLn stdout ""
    forM_ failed $ \(f, why) -> putStrLn ("FAIL " ++ f ++ "\n" ++ indent why)
  putStrLn (show (length results - length failed) ++ " passed, " ++ show (length failed)
            ++ " failed (" ++ show (round1 secs) ++ "s)")
  if null failed then exitSuccess else exitWith (ExitFailure 1)
  where
    round1 x = fromIntegral (round (x * 10) :: Int) / 10 :: Double
    indent = unlines . map ("    " ++) . take 40 . lines

-- | The tests under a path (a test file itself, or a directory searched
-- recursively; hidden directories and build output are skipped)
findTests :: [String] -> FilePath -> IO [FilePath]
findTests exclude path = do
  isDir <- doesDirectoryExist path
  if not isDir
    then pure [path | ".mi" `isSuffixOf` path]
    else do
      entries <- sort <$> listDirectory path
      fmap concat $ forM entries $ \e -> do
        let p = path </> e
        dir <- doesDirectoryExist p
        if dir
          then if skipDir e then pure [] else findTests exclude p
          else do
            t <- isTest p
            pure [normalise p | t]
  where
    skipDir e = "." `isPrefixOf` e || e `elem` ("dist-newstyle" : "bugs" : exclude)
    isTest p
      | takeExtension p /= ".mi" = pure False
      | "test_" `isPrefixOf` takeFileName p = pure True
      | otherwise = (||) <$> doesFileExist (dropExtension p <.> "expected")
                         <*> doesFileExist (p <.> "errors")

runAll :: TestOpts -> FilePath -> FilePath -> [FilePath] -> IO [(FilePath, Outcome)]
runAll opts self dir tests = do
  pending <- newIORef (zip [0 :: Int ..] tests)
  running <- newIORef []
  done <- newIORef []
  let jobs = max 1 (testJobs opts)
      loop = do
        -- start tests while there is room
        fill
        rs <- readIORef running
        ps <- readIORef pending
        unless (null rs && null ps) $ do
          forM_ rs $ \r -> do
            ec <- getProcessExitCode (rHandle r)
            now <- getCurrentTime
            let overdue = realToFrac (diffUTCTime now (rStarted r)) > (fromIntegral (testTimeout opts) :: Double)
            case ec of
              Just code -> finish r =<< judge (rFile r) code (rOut r) (rErr r)
              Nothing | overdue -> do
                terminateProcess (rHandle r)
                _ <- waitForProcess (rHandle r)
                finish r (Failed ("timed out after " ++ show (testTimeout opts) ++ "s"))
              Nothing -> pure ()
          threadDelay 20000
          loop
      fill = do
        rs <- readIORef running
        ps <- readIORef pending
        case ps of
          ((i, f) : rest) | length rs < jobs -> do
            writeIORef pending rest
            r <- start i f
            modifyIORef running (r :)
            fill
          _ -> pure ()
      start i f = do
        let out = dir </> (show i ++ ".out")
            err = dir </> (show i ++ ".err")
            args = testGlobal opts ++ ["run"] ++ ["--interpret" | testInterpret opts] ++ [f]
        hOut <- openFile out WriteMode
        hErr <- openFile err WriteMode
        hIn <- openFile (if os == "mingw32" then "NUL" else "/dev/null") ReadMode
        (_, _, _, h) <- createProcess (proc self args)
          { std_in = UseHandle hIn, std_out = UseHandle hOut, std_err = UseHandle hErr }
        now <- getCurrentTime
        pure (Running f h out err now)
      finish r outcome = do
        modifyIORef running (filter (\x -> rFile x /= rFile r))
        modifyIORef done ((rFile r, outcome) :)
        when (testVerbose opts || outcome /= Passed) $
          putStrLn ((if outcome == Passed then "ok   " else "FAIL ") ++ rFile r)
        hFlush stdout
  loop
  reverse <$> readIORef done

-- | Whether a finished test passed
judge :: FilePath -> ExitCode -> FilePath -> FilePath -> IO Outcome
judge file code outPath errPath = do
  out <- BS.readFile outPath
  err <- BS.readFile errPath
  let errorsFile = file <.> "errors"
      expectedFile = dropExtension file <.> "expected"
  hasErrors <- doesFileExist errorsFile
  hasExpected <- doesFileExist expectedFile
  if hasErrors
    then do
      wanted <- filter keep . lines <$> readFile errorsFile
      let missing = [w | w <- wanted, not (BS.pack (trim w) `BS.isInfixOf` err)]
      pure $ if null missing then Passed
             else Failed ("stderr is missing:\n" ++ unlines missing ++ "stderr was:\n" ++ BS.unpack err)
    else case code of
      ExitFailure n -> pure (Failed ("exit code " ++ show n ++ "\n" ++ BS.unpack err ++ BS.unpack out))
      ExitSuccess -> do
        let fails = [l | l <- BS.lines out, BS.pack "FAIL" `BS.isPrefixOf` l]
        if not (null fails)
          then pure (Failed (unlines (map BS.unpack fails)))
          else if hasExpected
            then do
              expected <- BS.readFile expectedFile
              pure $ if expected == out then Passed
                     else Failed ("output differs from " ++ expectedFile ++ ":\n" ++ firstDiff expected out)
            else pure Passed
  where
    keep l = not (all isSpace l) && not ("#" `isPrefixOf` l)
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | The first line where two outputs differ
firstDiff :: BS.ByteString -> BS.ByteString -> String
firstDiff a b = go (1 :: Int) (BS.lines a) (BS.lines b)
  where
    go n (x:xs) (y:ys) | x == y = go (n + 1) xs ys
    go n xs ys = "  line " ++ show n ++ ":\n    expected: " ++ line xs ++ "\n    got:      " ++ line ys
    line (l:_) = BS.unpack l
    line [] = "(end of output)"
