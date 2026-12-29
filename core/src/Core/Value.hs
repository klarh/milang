{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Runtime values, as the C runtime represents them, for the compiler's own
-- evaluation: the interpreter ("milang run --interpret") and the reducer's
-- constant folding both compute with these, through the primitives in
-- "Core.Prim".
module Core.Value
  ( Value(..)
  , FunSrc(..)
  , Thunk(..)
  , MiError(..)
  , PrimM(..)
  , Fold(..), FoldStop(..), runFold
  , mkRecord, mkCons, mkNil, mkJust, mkNothing, mkOk, mkErr
  , listToValue
  , wrapSized
  , parDepth
  , Fatal (..)
  , asFatal
  , insidePar
  ) where

import Control.Exception (Exception, SomeException, SomeAsyncException, throwIO, finally, catch, fromException, toException)
import Control.Concurrent (ThreadId, myThreadId, yield)
import System.Exit (ExitCode)
import qualified Data.Map.Strict as Map
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.ByteString as BS
import Data.IORef
import Data.Text (Text)
import Foreign.Ptr (Ptr)
import Core.Syntax (Expr)

-- | A runtime value.
--
-- Integers: the C runtime's plain ints and its arbitrary-precision
-- ("width 0") sized ints behave identically, so both are 'VInt'.
-- Fixed-width ints ('VSized') hold their already-wrapped value.
data Value
  = VInt !Integer
  | VSized !Int !Bool !Integer        -- ^ width (1..), signed, value
  | VFloat !Double
  | VFloat32 !Float
  | VStr !BS.ByteString               -- ^ bytes (UTF-8 for text)
  | VRec !Text ![(Text, Value)]       -- ^ tag ("" for anonymous); fields may be thunks
  | VFun !Text (Value -> IO Value) !(Maybe FunSrc)
                                      -- ^ a function (label for debugging),
                                      --   and the code it was made from
  | VQFun !Text (Value -> IO Value)   -- ^ a function whose parameter is
                                      --   quoted (#x): it receives its
                                      --   argument unevaluated, as a thunk
  | VBuiltin !Text (Value -> IO Value) -- ^ a builtin (or one partially applied)
  | VCFun !(Ptr ()) (Value -> IO Value) -- ^ a C runtime function (FFI): its
                                      --   handle, and how to call it
  | VThunk !(IORef Thunk)             -- ^ a lazy value (~expr, lazy bindings)
  | VPtr !(Ptr ())                    -- ^ a raw C pointer (FFI)
  | VExt !Text !(Ptr ()) !(Ptr ())    -- ^ an opaque C runtime value (FFI):
                                      --   kind ("managed"), handle, raw pointer

-- | The code a function value was made from: its lambda, and where each
-- name the lambda uses lives: Nothing, outside the evaluated expression (a
-- definition or builtin the caller has too); Just Nothing, in its outermost
-- block (the definitions it was given); Just (Just v), a value it captured.
-- The reducer turns a function the interpreter computed back into code
-- with this.
data FunSrc = FunSrc Expr (Text -> IO (Maybe (Maybe Value)))

-- (Forcing: by which thread; another thread meeting it waits for the value)
data Thunk = Pending (IO Value) | Forcing !ThreadId | Forced Value

-- | A runtime error: the program stops with this message.
newtype MiError = MiError Text deriving Show
instance Exception MiError

-- | An error that stops the program even inside world.task.try: one raised
-- in a par half or in a task (it reaches the task that spawned it as this).
newtype Fatal = Fatal SomeException deriving Show
instance Exception Fatal

-- | An exception as a Fatal one (exits and Fatal ones as they are).
asFatal :: SomeException -> SomeException
asFatal e
  | Just (_ :: Fatal) <- fromException e = e
  | Just (_ :: ExitCode) <- fromException e = e
  | Just (_ :: SomeAsyncException) <- fromException e = e
  | otherwise = toException (Fatal e)

-- | Where primitives run: the interpreter (IO, where lazy values can be
-- forced) or the reducer's constant folding ('Fold', which only ever sees
-- fully known values).
class Monad m => PrimM m where
  -- | Weak head normal form (forces thunks; other values are unchanged).
  forceV :: Value -> m Value
  -- | A runtime error.
  failV :: Text -> m a
  -- | Inside a par half (where the world's effects are refused).
  withinPar :: m a -> m a

instance PrimM IO where
  forceV v0@(VThunk ref) = do
    st <- readIORef ref
    case st of
      Forced v -> pure v
      _ -> do
        me <- myThreadId
        claim <- atomicModifyIORef' ref $ \s -> case s of
          Pending act -> (Forcing me, Right act)
          other -> (other, Left other)
        case claim of
          Right act -> do
            v <- act >>= forceV
            writeIORef ref (Forced v)
            pure v
          Left (Forced v) -> pure v
          Left (Forcing t)
            | t == me -> throwIO (MiError "infinite loop: a lazy value depends on itself")
            | otherwise -> yield >> forceV v0   -- (another task is computing it)
          Left (Pending _) -> forceV v0
  forceV v = pure v
  failV msg = throwIO (MiError msg)
  withinPar act = do
    me <- myThreadId
    atomicModifyIORef' parDepth (\m -> (Map.insertWith (+) me 1 m, ()))
    (act `catch` (\e -> throwIO (asFatal e)))
      `finally` atomicModifyIORef' parDepth (\m -> (Map.update (\d -> if d <= 1 then Nothing else Just (d - 1)) me m, ()))

-- | Constant folding: an error becomes an Error node; meeting something that
-- isn't a known value (a lazy value) means the expression can't be folded.
data FoldStop = FoldErr Text | FoldStuck
newtype Fold a = Fold (Either FoldStop a)

runFold :: Fold a -> Either FoldStop a
runFold (Fold r) = r

instance Functor Fold where
  fmap f (Fold r) = Fold (fmap f r)
instance Applicative Fold where
  pure = Fold . Right
  Fold f <*> Fold x = Fold (f <*> x)
instance Monad Fold where
  Fold r >>= k = Fold (r >>= runFold . k)
instance PrimM Fold where
  forceV (VThunk _) = Fold (Left FoldStuck)
  forceV v = pure v
  failV = Fold . Left . FoldErr
  withinPar = id

-- | How many par halves each thread is evaluating (effects are refused
-- inside); tasks (world.task) are threads of their own.
parDepth :: IORef (Map.Map ThreadId Int)
parDepth = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE parDepth #-}

-- | Whether this thread is inside a par half.
insidePar :: IO Bool
insidePar = do
  m <- readIORef parDepth
  if Map.null m then pure False else Map.member <$> myThreadId <*> pure m

mkRecord :: Text -> [(Text, Value)] -> Value
mkRecord = VRec

mkCons :: Value -> Value -> Value
mkCons h t = VRec "Cons" [("head", h), ("tail", t)]

mkNil :: Value
mkNil = VRec "Nil" []

mkJust :: Value -> Value
mkJust v = VRec "Just" [("val", v)]

mkNothing :: Value
mkNothing = VRec "Nothing" []

mkOk :: Value -> Value
mkOk v = VRec "Ok" [("value", v)]

mkErr :: BS.ByteString -> Value
mkErr msg = VRec "Err" [("msg", VStr msg)]

listToValue :: [Value] -> Value
listToValue = foldr mkCons mkNil

-- | A fixed-width integer: wrap to the width (at most 64 bits, like the C
-- runtime's 64-bit storage) and interpret as signed or unsigned.
wrapSized :: Int -> Bool -> Integer -> Value
wrapSized w s n = VSized w s (wrapTo (min w 64) s n)
  where
    wrapTo k signed v
      | signed    = let half = 2 ^ (k - 1) in ((v + half) `mod` (2 * half)) - half
      | otherwise = v `mod` (2 ^ k)
