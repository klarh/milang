{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}
-- | The semantics of milang's primitive operations: operators, the runtime
-- builtins, truthiness, equality and formatting.
--
-- This is the compiler's single definition of them.  The interpreter runs
-- them on live values and the reducer folds constants with them, so a
-- constant expression and the same computation done at run time always
-- agree.  The C runtime (runtime/milang_runtime.c) is the other
-- implementation, used by compiled programs; tests/builtin_semantics.mi and
-- running every test under both backends keep the two in step.
module Core.Prim
  ( Prim(..)
  , prims, lookupPrim, lastErrorCall
  , binop, binopNames
  , truthy, valsEqual, typeName
  , formatValue, formatBytes
  , fmtDouble, toDouble
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), xor)
import Data.Char (isDigit)
import Data.Int (Int64)
import Data.Word (Word8, Word64)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Foreign.C.String (CString)
import Foreign.C.Types (CInt(..), CDouble(..))
import Foreign.Marshal.Alloc (allocaBytes, alloca)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import GHC.Float (float2Double, double2Float, castFloatToWord32, castWord32ToFloat, castDoubleToWord64, castWord64ToDouble)
import System.IO.Unsafe (unsafeDupablePerformIO, unsafePerformIO)
import Data.IORef (IORef, newIORef, writeIORef)

import Core.Value

-- ── libc-backed formatting and parsing ──────────────────────────────

foreign import ccall unsafe "milang_fmt_g" c_fmt_g :: CDouble -> CString -> CInt -> CInt -> IO CInt
foreign import ccall unsafe "milang_fmath1" c_fmath1 :: CInt -> CDouble -> Ptr CInt -> IO CDouble
foreign import ccall unsafe "milang_fmath2" c_fmath2 :: CInt -> CDouble -> CDouble -> Ptr CInt -> IO CDouble

-- | std/math's libm call, through the same C code as the runtime, so folded
-- and runtime results are bit-identical. Nothing for an unknown op.
fmath1 :: Int -> Double -> Maybe Double
fmath1 op x = unsafeDupablePerformIO $ alloca $ \ok -> do
  r <- c_fmath1 (fromIntegral op) (CDouble x) ok
  good <- peek ok
  pure (if good /= 0 then Just (realToFrac r) else Nothing)

fmath2 :: Int -> Double -> Double -> Maybe Double
fmath2 op x y = unsafeDupablePerformIO $ alloca $ \ok -> do
  r <- c_fmath2 (fromIntegral op) (CDouble x) (CDouble y) ok
  good <- peek ok
  pure (if good /= 0 then Just (realToFrac r) else Nothing)

foreign import ccall unsafe "milang_fmt_ptr" c_fmt_ptr :: Ptr () -> CString -> CInt -> IO CInt
foreign import ccall unsafe "milang_strtod" c_strtod :: CString -> Ptr CDouble -> IO CInt

-- | A float as the runtime prints it: %g style with the fewest digits that
-- round-trip, with nan/inf spelled the same on every platform.
fmtDouble :: Double -> BS.ByteString
fmtDouble = fmtFloatWith 0

-- | A Float32 as the runtime prints it (shortest form that round-trips as
-- a float, not a double).
fmtFloat32 :: Float -> BS.ByteString
fmtFloat32 = fmtFloatWith 1 . float2Double

fmtFloatWith :: CInt -> Double -> BS.ByteString
fmtFloatWith is32 d
  | isNaN d = "nan"
  | isInfinite d = if d > 0 then "inf" else "-inf"
  | otherwise = unsafeDupablePerformIO $ allocaBytes 64 $ \buf -> do
      n <- c_fmt_g (CDouble d) buf 64 is32
      BS.packCStringLen (buf, fromIntegral n)

fmtPtr :: Ptr () -> BS.ByteString
fmtPtr p = unsafeDupablePerformIO $ allocaBytes 64 $ \buf -> do
  n <- c_fmt_ptr p buf 64
  BS.packCStringLen (buf, fromIntegral n)

-- | C strtod over the whole string: Just the value if every byte is used.
strtodAll :: BS.ByteString -> Maybe Double
strtodAll s = unsafeDupablePerformIO $ BS.useAsCString s $ \cs -> alloca $ \out -> do
  used <- c_strtod cs out
  CDouble d <- peek out
  pure (if used > 0 && fromIntegral used == BS.length s then Just d else Nothing)

-- ── Numbers ─────────────────────────────────────────────────────────

intOf :: Value -> Maybe Integer
intOf (VInt n) = Just n
intOf (VSized _ _ n) = Just n
intOf _ = Nothing

-- | A number as a Double (Ints converted)
floatOf :: Value -> Maybe Double
floatOf v = case v of
  VFloat x -> Just x
  VFloat32 x -> Just (realToFrac x)
  _ -> fromInteger <$> intOf v

isNumeric :: Value -> Bool
isNumeric v = case v of
  VInt _ -> True; VSized {} -> True; VFloat _ -> True; VFloat32 _ -> True; _ -> False

fitsI64 :: Integer -> Bool
fitsI64 n = n >= -9223372036854775808 && n <= 9223372036854775807

-- | Integer -> Double, correctly rounded (as the runtime converts).
intToDouble :: Integer -> Double
intToDouble n
  | fitsI64 n = fromIntegral (fromInteger n :: Int64)
  | otherwise = fromRational (fromInteger n)

-- | A number as a Double (mi_to_float).
toDouble :: Value -> Double
toDouble (VFloat d) = d
toDouble (VFloat32 f) = float2Double f
toDouble v = maybe 0 intToDouble (intOf v)

-- | A number as a Float (mi_to_float32): big integers go through double.
toFloat32 :: Value -> Float
toFloat32 (VFloat32 f) = f
toFloat32 (VFloat d) = double2Float d
toFloat32 v = case intOf v of
  Just n | fitsI64 n -> fromIntegral (fromInteger n :: Int64)
         | otherwise -> double2Float (intToDouble n)
  Nothing -> 0

-- | The runtime's conversion of an integer to int64 (mi_int_val_i64 /
-- mi_bn_to_i64): the low 64 bits of the magnitude, then the sign.
toI64 :: Integer -> Int64
toI64 n
  | fitsI64 n = fromInteger n
  | otherwise = let m = fromInteger (abs n `mod` 18446744073709551616) :: Word64
                    v = fromIntegral m :: Int64
                in if n < 0 then negate v else v

-- | Index arguments: integers, saturating beyond int64 (mi_expect_index).
saturate :: Integer -> Int64
saturate n
  | n > 9223372036854775807 = maxBound
  | n < -9223372036854775808 = minBound
  | otherwise = fromInteger n

-- | Square-and-multiply in doubles, exactly as mi_float_pow.
floatPow :: Double -> Int64 -> Double
floatPow b0 e =
  let neg = e < 0
      ue = if neg then fromIntegral (negate (e + 1)) + 1 else fromIntegral e :: Word64
      go !r !b !u
        | u == 0 = r
        | otherwise = let r' = if u .&. 1 == 1 then r * b else r
                          u' = u `div` 2
                          b' = if u' > 0 then b * b else b
                      in go r' b' u'
      r0 = go 1.0 b0 ue
  in if neg then 1.0 / r0 else r0

-- | Exponentiation modulo 2^64 (fixed-width **).
powMod64 :: Integer -> Integer -> Integer
powMod64 base e = go 1 (base `mod` m) e
  where
    m = 18446744073709551616
    go !acc !b !k
      | k <= 0 = acc
      | otherwise = go (if odd k then acc * b `mod` m else acc) (b * b `mod` m) (k `div` 2)

boolV :: Bool -> Value
boolV b = VInt (if b then 1 else 0)

-- ── Truthiness, equality, type names ───────────────────────────────

truthy :: PrimM m => Value -> m Bool
truthy v0 = do
  v <- forceV v0
  pure $ case v of
    VInt n -> n /= 0
    VSized _ _ n -> n /= 0
    VFloat d -> d /= 0
    VFloat32 f -> f /= 0
    VStr s -> not (BS.null s)
    VRec tag fs -> not ((tag == "False" || tag == "Nil" || tag == "Nothing") && null fs)
    _ -> True

-- | Structural equality (mi_vals_equal).
valsEqual :: PrimM m => Value -> Value -> m Bool
valsEqual a0 b0 = do
  a <- forceV a0
  b <- forceV b0
  case (a, b) of
    _ | Just x <- intOf a, Just y <- intOf b -> pure (x == y)
    (VFloat x, VFloat y) -> pure (x == y)
    (VFloat32 x, VFloat32 y) -> pure (x == y)
    -- Mixed numbers compare by value, as < and the native runtime do
    _ | Just x <- floatOf a, Just y <- floatOf b -> pure (x == y)
    (VStr x, VStr y) -> pure (x == y)
    -- True is 1 and False is 0, to == (comparisons give 1 or 0)
    (VRec t [], _) | Just n <- boolNum t, Just y <- floatOf b -> pure (y == n)
    (_, VRec t []) | Just n <- boolNum t, Just x <- floatOf a -> pure (x == n)
    (VRec t1 f1, VRec t2 f2)
      | t1 /= t2 || length f1 /= length f2 -> pure False
      | otherwise -> allM (zip f1 f2)
    (VPtr p, VPtr q) -> pure (p == q)
    (VExt k1 _ p, VExt k2 _ q) | not (isUninit k1), kind k1 == kind k2 -> pure (p == q)
    _ -> pure False
  where
    boolNum t = lookup t [("True", 1), ("False", 0)]
    isUninit k = k == "uninitialized"
    kind = T.takeWhile (/= ':')
    allM [] = pure True
    allM (((n1, v1), (n2, v2)) : rest)
      | n1 /= n2 = pure False
      | otherwise = do
          e <- valsEqual v1 v2
          if e then allM rest else pure False

-- | The type name used in runtime error messages (mi_type_name).
typeName :: Value -> Text
typeName v = case v of
  VInt _ -> "Int"; VSized {} -> "Int"
  VFloat _ -> "Float"; VFloat32 _ -> "Float"
  VStr _ -> "String"
  VRec tag _ -> if T.null tag then "record" else tag
  VFun {} -> "function"; VQFun _ _ -> "function"; VBuiltin _ _ -> "function"; VCFun _ _ -> "function"; VThunk _ -> "function"
  VPtr _ -> "pointer"; VExt {} -> "pointer"

-- ── Operators ───────────────────────────────────────────────────────

-- | Operators the runtime implements directly (everything else is a
-- function call).
binopNames :: [Text]
binopNames = ["+", "-", "*", "/", "%", "**", "==", "/=", "<", ">", "<=", ">=", ":"]

-- | A binary operator (mi_binop).
binop :: PrimM m => Text -> Value -> Value -> m Value
binop op a0 b0 = do
  a <- forceV a0
  b <- forceV b0
  case op of
    ":"  -> pure (mkCons a b)
    "==" -> boolV <$> valsEqual a b
    "/=" -> boolV . not <$> valsEqual a b
    _ -> arith op a b

typeError :: PrimM m => Text -> Value -> Value -> m a
typeError op a b = failV (T.concat ["type error: cannot apply operator ", op, " to ", typeName a, " and ", typeName b])

arith :: PrimM m => Text -> Value -> Value -> m Value
arith op a@(VStr x) b@(VStr y) = case op of
  "+"  -> pure (VStr (x <> y))
  "<"  -> pure (boolV (x < y))
  ">"  -> pure (boolV (x > y))
  "<=" -> pure (boolV (x <= y))
  ">=" -> pure (boolV (x >= y))
  _    -> typeError op a b
arith op a b
  | not (isNumeric a && isNumeric b) = typeError op a b
  | isF64 a || isF64 b =
      let x = toDouble a; y = toDouble b in case op of
        "+" -> pure (VFloat (x + y))
        "-" -> pure (VFloat (x - y))
        "*" -> pure (VFloat (x * y))
        "/" -> pure (VFloat (x / y))
        "**" | Just e <- intOf b -> pure (VFloat (floatPow x (toI64 e)))
             | otherwise -> pure (VFloat (x ** y))
        _ -> floatCmp op x y
  | isF32 a || isF32 b =
      let x = toFloat32 a; y = toFloat32 b in case op of
        "+" -> pure (VFloat32 (x + y))
        "-" -> pure (VFloat32 (x - y))
        "*" -> pure (VFloat32 (x * y))
        "/" -> pure (VFloat32 (x / y))
        "**" | Just e <- intOf b -> pure (VFloat32 (double2Float (floatPow (float2Double x) (toI64 e))))
             | otherwise -> pure (VFloat32 (x ** y))
        _ -> floatCmp op x y
  | Just x <- intOf a, Just y <- intOf b = intArith op a b x y
  | otherwise = typeError op a b
  where
    isF64 v = case v of VFloat _ -> True; _ -> False
    isF32 v = case v of VFloat32 _ -> True; _ -> False
    floatCmp :: (PrimM m, Ord n) => Text -> n -> n -> m Value
    floatCmp o x y = case o of
      "<"  -> pure (boolV (x < y))
      ">"  -> pure (boolV (x > y))
      "<=" -> pure (boolV (x <= y))
      ">=" -> pure (boolV (x >= y))
      _    -> typeError o a b

intArith :: PrimM m => Text -> Value -> Value -> Integer -> Integer -> m Value
intArith op a b x y
  | (op == "/" || op == "%") && y == 0 = failV "division by zero"
  | op == "**" && y < 0 = failV "negative exponent in integer **"
  | otherwise = case op of
      "<"  -> pure (boolV (x < y))
      ">"  -> pure (boolV (x > y))
      "<=" -> pure (boolV (x <= y))
      ">=" -> pure (boolV (x >= y))
      "+"  -> pure (result (x + y))
      "-"  -> pure (result (x - y))
      "*"  -> pure (result (x * y))
      "/"  -> pure (result (x `quot` y))
      "%"  -> pure (result (x `rem` y))
      "**" -> pure $ case width of
                Just _  -> result (powMod64 x y)
                Nothing -> VInt (x ^ y)
      _ -> failV ("unknown operator: " <> op)
  where
    -- the fixed-width operand(s) decide the result's width and signedness
    width = case (a, b) of
      (VSized w1 s1 _, VSized w2 s2 _) -> Just (max w1 w2, s1 || s2)
      (VSized w s _, _) -> Just (w, s)
      (_, VSized w s _) -> Just (w, s)
      _ -> Nothing
    result n = case width of
      Just (w, s) -> wrapSized w s n
      Nothing -> VInt n

-- | Bitwise operators: integers are infinite two's complement; fixed-width
-- operands follow the arithmetic width rules.
bitop :: PrimM m => Text -> (Integer -> Integer -> Integer) -> Value -> Value -> m Value
bitop fn f a0 b0 = do
  a <- forceV a0
  b <- forceV b0
  case (intOf a, intOf b) of
    (Just x, Just y) -> pure $ case (a, b) of
      (VSized w1 s1 _, VSized w2 s2 _) -> wrapSized (max w1 w2) (s1 || s2) (f x y)
      (VSized w s _, _) -> wrapSized w s (f x y)
      (_, VSized w s _) -> wrapSized w s (f x y)
      _ -> VInt (f x y)
    _ -> failV (T.concat ["type error: ", fn, " expects Ints, got ", typeName a, " and ", typeName b])

-- ── Formatting ──────────────────────────────────────────────────────

-- | toString / printing (mi_format_val_buf).
formatValue :: PrimM m => Value -> m BS.ByteString
formatValue v = BL.toStrict . B.toLazyByteString <$> formatB v

-- | Bytes of a value as printed: strings are written as they are.
formatBytes :: PrimM m => Value -> m BS.ByteString
formatBytes v0 = do
  v <- forceV v0
  case v of
    VStr s -> pure s
    _ -> formatValue v

formatB :: PrimM m => Value -> m B.Builder
formatB v0 = do
  v <- forceV v0
  case v of
    VInt n -> pure (B.integerDec n)
    VSized _ _ n -> pure (B.integerDec n)
    VFloat d -> pure (B.byteString (fmtDouble d))
    VFloat32 f -> pure (B.byteString (fmtFloat32 f))
    VStr s -> pure (B.byteString s)
    VRec tag fs -> do
      items <- consItems v
      case items of
        Just xs -> do
          bs <- mapM formatB xs
          pure ("[" <> mconcat (sepBy ", " bs) <> "]")
        Nothing
          | not (T.null tag) && null fs -> pure (B.byteString (TE.encodeUtf8 tag))
          | otherwise -> do
              -- (x = 1; y = 2), a tuple (1, 2) or (1,), Tag (...), ()
              let tuple = and [n == T.pack ('_' : show i) | (i, (n, _)) <- zip [0 :: Int ..] fs]
              parts <- mapM (\(n, fv) -> do
                         b <- formatB fv
                         pure (if tuple then b else B.byteString (TE.encodeUtf8 n) <> " = " <> b)) fs
              let open = if T.null tag then "(" else B.byteString (TE.encodeUtf8 tag) <> " ("
                  close = if tuple && length fs == 1 then ",)" else ")"
              pure (open <> mconcat (sepBy (if tuple then ", " else "; ") parts) <> close)
    VFun {} -> pure "<closure>"
    VQFun _ _ -> pure "<closure>"
    VBuiltin _ _ -> pure "<closure>"
    VCFun _ _ -> pure "<closure>"
    VThunk _ -> pure "<closure>"
    VPtr p -> pure ("<ptr:" <> B.byteString (fmtPtr p) <> ">")
    VExt k _ raw
      | "ptr:" `T.isPrefixOf` k -> pure ("<ptr:" <> B.byteString (fmtPtr raw) <> ">")
      | otherwise -> pure ("<managed:" <> B.byteString (fmtPtr raw) <> ">")
  where
    sepBy _ [] = []
    sepBy s (x:xs) = x : concatMap (\y -> [s, y]) xs

-- | The elements of a proper list (Cons cells with two fields ending in a
-- field-less Nil), forcing lazy tails; Nothing for any other value.
consItems :: PrimM m => Value -> m (Maybe [Value])
consItems = go []
  where
    go acc v0 = do
      v <- forceV v0
      case v of
        VRec "Nil" [] -> pure (Just (reverse acc))
        VRec "Cons" [(_, h), (_, t)] -> go (h : acc) t
        _ -> pure Nothing

-- ── Builtins ────────────────────────────────────────────────────────

-- | A runtime builtin: its arity and its meaning once all arguments are
-- supplied.
data Prim = Prim
  { primName  :: Text
  , primArity :: Int
  , primRun   :: forall m. PrimM m => [Value] -> m Value
  }

lookupPrim :: Text -> Maybe Prim
lookupPrim n = Map.lookup n primMap

primMap :: Map.Map Text Prim
primMap = Map.fromList [(primName p, p) | p <- prims]

expectString :: PrimM m => Text -> Value -> m BS.ByteString
expectString fn v0 = do
  v <- forceV v0
  case v of
    VStr s -> pure s
    _ -> failV (T.concat ["type error: ", fn, " expects a String, got ", typeName v])

expectIndex :: PrimM m => Text -> Value -> m Int64
expectIndex fn v0 = do
  v <- forceV v0
  case intOf v of
    Just n -> pure (saturate n)
    Nothing -> failV (T.concat ["type error: ", fn, " expects an Int index, got ", typeName v])

clampIdx :: Int64 -> Int -> Int
clampIdx i n = fromIntegral (max 0 (min (fromIntegral n) i))

isTag :: Text -> Value -> Bool
isTag t (VRec tag _) = tag == t
isTag _ _ = False

decodeLenient :: BS.ByteString -> Text
decodeLenient = TE.decodeUtf8With TEE.lenientDecode

-- | Byte-string search (all occurrences are non-overlapping, left to right).
breakOn :: BS.ByteString -> BS.ByteString -> (BS.ByteString, BS.ByteString)
breakOn = BS.breakSubstring

splitOnBytes :: BS.ByteString -> BS.ByteString -> [BS.ByteString]
splitOnBytes delim = go
  where
    go s = case breakOn delim s of
      (before, rest)
        | BS.null rest -> [before]
        | otherwise -> before : go (BS.drop (BS.length delim) rest)

replaceBytes :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
replaceBytes old new s
  | BS.null old = s
  | otherwise = BS.intercalate new (splitOnBytes old s)

isTrimSpace :: Word8 -> Bool
isTrimSpace c = c == 32 || c == 9 || c == 10 || c == 13

-- C isspace in the C locale
isCSpace :: Word8 -> Bool
isCSpace c = c == 32 || (c >= 9 && c <= 13)

floatToInt :: PrimM m => Text -> (Double -> Integer) -> Value -> m Value
floatToInt fn conv v0 = do
  v <- forceV v0
  case v of
    VInt _ -> pure v
    VSized {} -> pure v
    _ | isNumeric v ->
          let d = toDouble v
          in if isNaN d || isInfinite d
               then failV (T.concat [fn, ": cannot convert ", nonFinite d, " to Int"])
               else pure (VInt (conv d))
      | otherwise -> failV (T.concat ["type error: ", fn, " expects a number, got ", typeName v])
  where nonFinite d | isNaN d = "nan" | d > 0 = "inf" | otherwise = "-inf"

-- | C round(): halves away from zero.
roundHalfAway :: Double -> Integer
roundHalfAway f = let (n, r) = properFraction f :: (Integer, Double)
                  in if abs r >= 0.5 then n + (if f < 0 then -1 else 1) else n

sizedConvert :: PrimM m => Bool -> [Value] -> m Value
sizedConvert signed [w0, v0] = do
  w <- forceV w0
  v <- forceV v0
  let width = maybe 0 fromInteger (intOf w)
  case intOf v of
    Just n | width == 0 -> pure (VInt n)
           | otherwise -> pure (wrapSized width signed n)
    Nothing -> failV (T.concat ["type error: ", if signed then "Int'" else "UInt'", " expects an Int, got ", typeName v])
sizedConvert _ _ = failV "internal error: bad arity"

prims :: [Prim]
prims =
  [ Prim "if" 3 $ \[c, t, e] -> do
      b <- truthy c
      pure (if b then t else e)
  , Prim "_truthy" 1 $ \[v] -> boolV <$> truthy v
  , Prim "len" 1 $ \[v] -> primLen v
  , Prim "slice" 3 $ \[v0, st0, en0] -> do
      v <- forceV v0
      case v of
        VStr _ -> pure ()
        _ | isTag "Nil" v || isTag "Cons" v -> pure ()
          | otherwise -> failV ("type error: slice expects a String or List, got " <> typeName v)
      st <- expectIndex "slice" st0
      en <- expectIndex "slice" en0
      case v of
        VStr s -> do
          let n = BS.length s
              e = clampIdx en n
              b = min e (clampIdx st n)
          pure (VStr (BS.take (e - b) (BS.drop b s)))
        _ -> do
          rest <- dropList (max 0 st) v
          let count = en - max 0 st
          listToValue <$> takeList (max 0 count) rest
  , Prim "indexOf" 2 $ \[h0, n0] -> do
      h <- expectString "indexOf" h0
      n <- expectString "indexOf" n0
      pure $ case breakOn n h of
        (before, rest) | BS.null rest && not (BS.null n) -> VInt (-1)
                       | otherwise -> VInt (fromIntegral (BS.length before))
  , Prim "split" 2 $ \[s0, d0] -> do
      s <- expectString "split" s0
      d <- expectString "split" d0
      pure $ listToValue $ map VStr $
        if BS.null d then map BS.singleton (BS.unpack s) else splitOnBytes d s
  , Prim "_joinStr" 2 $ \[s0, l0] -> do
      s <- expectString "join" s0
      parts <- joinParts l0
      pure (VStr (BS.intercalate s parts))
  , Prim "trim" 1 $ \[s0] -> do
      s <- expectString "trim" s0
      pure (VStr (BS.dropWhileEnd isTrimSpace (BS.dropWhile isTrimSpace s)))
  , Prim "toUpper" 1 $ \[s0] -> do
      s <- expectString "toUpper" s0
      pure (VStr (BS.map (\c -> if c >= 97 && c <= 122 then c - 32 else c) s))
  , Prim "toLower" 1 $ \[s0] -> do
      s <- expectString "toLower" s0
      pure (VStr (BS.map (\c -> if c >= 65 && c <= 90 then c + 32 else c) s))
  , Prim "replace" 3 $ \[s0, o0, n0] -> do
      s <- expectString "replace" s0
      o <- expectString "replace" o0
      n <- expectString "replace" n0
      pure (VStr (replaceBytes o n s))
  , Prim "toString" 1 $ \[v] -> VStr <$> formatValue v
  , Prim "_toString" 1 $ \[v] -> VStr <$> formatValue v
  , Prim "toInt" 1 $ \[v0] -> do
      v <- forceV v0
      pure $ case v of
        _ | Just n <- intOf v -> mkJust (VInt n)
        VFloat d -> truncFloat d
        VFloat32 f -> truncFloat (float2Double f)
        VStr s -> maybe mkNothing (mkJust . VInt) (parseIntStrict s)
        _ -> mkNothing
  , Prim "toFloat" 1 $ \[v0] -> do
      v <- forceV v0
      pure $ case v of
        _ | isNumeric v -> mkJust (VFloat (toDouble v))
        VStr s | BS.null s || isCSpace (BS.head s) -> mkNothing
               | otherwise -> maybe mkNothing (mkJust . VFloat) (strtodAll s)
        _ -> mkNothing
  , Prim "float" 1 $ \[v0] -> do
      v <- forceV v0
      if isNumeric v then pure (VFloat (toDouble v))
        else failV ("type error: float expects a number, got " <> typeName v)
  , Prim "round" 1 $ \[v] -> floatToInt "round" roundHalfAway v
  , Prim "floor" 1 $ \[v] -> floatToInt "floor" floor v
  , Prim "ceil" 1 $ \[v] -> floatToInt "ceil" ceiling v
  , Prim "fields" 1 $ \[v0] -> do
      v <- forceV v0
      pure $ case v of
        VRec _ fs -> listToValue (map snd fs)
        _ -> mkNil
  , Prim "fieldNames" 1 $ \[v0] -> do
      v <- forceV v0
      pure $ case v of
        VRec _ fs -> listToValue [VStr (TE.encodeUtf8 n) | (n, _) <- fs]
        _ -> mkNil
  , Prim "tag" 1 $ \[v0] -> do
      v <- forceV v0
      pure $ case v of
        VRec t _ -> VStr (TE.encodeUtf8 t)
        _ -> VStr ""
  , Prim "pointerType" 1 $ \[v0] -> do
      v <- forceV v0
      -- (a nullable pointer from C arrives as Just p, as C accepts it)
      inner <- case v of
        VRec "Just" ((_, p) : _) -> forceV p
        _ -> pure v
      pure $ VStr $ case inner of
        VExt k _ _ -> TE.encodeUtf8 (T.drop 1 (T.dropWhile (/= ':') k))
        _ -> ""
  , Prim "typeOf" 1 $ \[v0] -> do
      v <- forceV v0
      pure $ VStr $ case v of
        VInt _ -> "Int"; VSized {} -> "Int"
        VFloat _ -> "Float"; VFloat32 _ -> "Float"
        VStr _ -> "Str"
        VRec _ _ -> "Record"
        VPtr _ -> "Pointer"; VExt {} -> "Pointer"
        _ -> "Function"
  , Prim "getField" 2 $ \[r0, n0] -> do
      r <- forceV r0
      case r of
        VRec _ fs -> do
          n <- forceV n0
          pure $ case n of
            VStr name | (v:_) <- [fv | (fn, fv) <- fs, TE.encodeUtf8 fn == name] -> mkJust v
            _ -> mkNothing
        _ -> pure mkNothing
  , Prim "setField" 3 $ \[r0, n0, val] -> do
      r <- forceV r0
      case r of
        VRec tag fs -> do
          n <- forceV n0
          case n of
            VStr nameB ->
              let name = decodeLenient nameB
                  found = any ((== name) . fst) fs
              in pure $ VRec tag $ if found
                   then [(fn, if fn == name then val else fv) | (fn, fv) <- fs]
                   else fs ++ [(name, val)]
            _ -> pure r
        _ -> pure r
  , Prim "error" 1 $ \[m0] -> do
      m <- forceV m0
      msg <- case m of
        VStr s -> pure s
        _ -> formatValue m
      -- (noted for the compile-time evaluator, whatever runs this)
      let m' = decodeLenient msg
      unsafePerformIO (writeIORef lastErrorCall (Just m')) `seq` failV m'
  , Prim "byteAt" 2 $ \[s0, i0] -> do
      s <- expectString "byteAt" s0
      i <- expectIndex "byteAt" i0
      pure $ if i < 0 || i >= fromIntegral (BS.length s) then mkNothing
             else mkJust (VInt (fromIntegral (BS.index s (fromIntegral i))))
  , Prim "pack" 2 $ \[f0, l0] -> do
      f <- expectFormat "pack" f0
      vs <- listValues l0
      parts <- mapM (packOne f) vs
      pure (VStr (BL.toStrict (B.toLazyByteString (mconcat parts))))
  , Prim "unpack" 2 $ \[f0, s0] -> do
      f <- expectFormat "unpack" f0
      s <- expectString "unpack" s0
      let w = fmtWidth f
      if BS.length s `mod` w /= 0
        then failV (T.concat ["unpack: ", T.pack (show (BS.length s)), " bytes are not a whole number of ", fmtName f
                             , " (", T.pack (show w), " bytes each)"])
        else pure (listToValue [ unpackOne f s (i * w) | i <- [0 .. BS.length s `div` w - 1] ])
  , Prim "unpackAt" 3 $ \[f0, s0, i0] -> do
      f <- expectFormat "unpackAt" f0
      s <- expectString "unpackAt" s0
      i <- expectIndex "unpackAt" i0
      let w = fmtWidth f
      pure $ if i < 0 || (i + 1) * fromIntegral w > fromIntegral (BS.length s) then mkNothing
             else mkJust (unpackOne f s (fromIntegral i * w))
  , Prim "fromByte" 1 $ \[n0] -> do
      n <- forceV n0
      case intOf n of
        Nothing -> failV ("type error: fromByte expects an Int, got " <> typeName n)
        Just k | k < 0 || k > 255 -> do
                   shown <- formatValue n
                   failV (T.concat ["fromByte: ", decodeLenient shown, " is not a byte (0-255)"])
               | otherwise -> pure (VStr (BS.singleton (fromInteger k)))
  , Prim "bitAnd" 2 $ \[a, b] -> bitop "bitAnd" (.&.) a b
  , Prim "bitOr" 2 $ \[a, b] -> bitop "bitOr" (.|.) a b
  , Prim "bitXor" 2 $ \[a, b] -> bitop "bitXor" xor a b
  -- par a b: (a, b). The interpreter evaluates the two in turn (the C
  -- runtime in parallel); either way they may not use the world's effects.
  , Prim "_par" 2 $ \[a0, b0] -> do
      (a, b) <- withinPar ((,) <$> forceV a0 <*> forceV b0)
      pure (VRec "" [("_0", a), ("_1", b)])
  , Prim "_fmath1" 2 $ \[o0, x0] -> do
      op <- expectIndex "_fmath1" o0
      x <- expectDouble "std/math" x0
      maybe (failV ("_fmath1: unknown operation " <> T.pack (show op))) (pure . VFloat)
        (fmath1 (fromIntegral op) x)
  , Prim "_fmath2" 3 $ \[o0, x0, y0] -> do
      op <- expectIndex "_fmath2" o0
      x <- expectDouble "std/math" x0
      y <- expectDouble "std/math" y0
      maybe (failV ("_fmath2: unknown operation " <> T.pack (show op))) (pure . VFloat)
        (fmath2 (fromIntegral op) x y)
  , Prim "__sized_int" 2 (sizedConvert True)
  , Prim "__sized_uint" 2 (sizedConvert False)
  ]
  where
    expectDouble fn v0 = do
      v <- forceV v0
      if isNumeric v then pure (toDouble v)
        else failV (T.concat ["type error: ", fn, " expects a number, got ", typeName v])
    truncFloat d
      | isNaN d || isInfinite d = mkNothing
      | otherwise = mkJust (VInt (truncate d))

primLen :: PrimM m => Value -> m Value
primLen v0 = do
  v <- forceV v0
  case v of
    VStr s -> pure (VInt (fromIntegral (BS.length s)))
    _ | isTag "Nothing" v -> pure (VInt 0)
      | isTag "Just" v -> pure (VInt 1)
      | isTag "Nil" v || isTag "Cons" v -> VInt <$> countList 0 v
      | otherwise -> failV ("type error: len expects a String, List or Maybe, got " <> typeName v)
  where
    countList !n c = do
      cur <- forceV c
      case cur of
        VRec "Cons" (_ : (_, t) : _) -> countList (n + 1) t
        _ -> pure n

-- | Skip n list cells (forcing tails).
dropList :: PrimM m => Int64 -> Value -> m Value
dropList n v0 = do
  v <- forceV v0
  case v of
    VRec "Cons" (_ : (_, t) : _) | n > 0 -> dropList (n - 1) t
    _ -> pure v

-- | The strings of a list (for join).
-- | A packing format (pack, unpack, unpackAt): a float of 4 or 8 bytes,
-- or an integer of 1, 2, 4 or 8 bytes, signed or not; little-endian
data PackFmt = PackFloat Int | PackInt Int Bool

packFormats :: [(Text, PackFmt)]
packFormats =
  [ ("f32", PackFloat 4), ("f64", PackFloat 8)
  , ("i8", PackInt 1 True), ("i16", PackInt 2 True), ("i32", PackInt 4 True), ("i64", PackInt 8 True)
  , ("u8", PackInt 1 False), ("u16", PackInt 2 False), ("u32", PackInt 4 False) ]

fmtWidth :: PackFmt -> Int
fmtWidth (PackFloat w) = w
fmtWidth (PackInt w _) = w

fmtName :: PackFmt -> Text
fmtName f = head ([ n | (n, g) <- packFormats, same f g ] ++ ["?"])
  where same (PackFloat a) (PackFloat b) = a == b
        same (PackInt a x) (PackInt b y) = a == b && x == y
        same _ _ = False

expectFormat :: PrimM m => Text -> Value -> m PackFmt
expectFormat fn v0 = do
  s <- expectString fn v0
  case lookup (decodeLenient s) packFormats of
    Just f -> pure f
    Nothing -> failV (T.concat [fn, ": unknown format \"", decodeLenient s
                               , "\" (f32 f64 i8 i16 i32 i64 u8 u16 u32)"])

-- | A list's elements, forced
listValues :: PrimM m => Value -> m [Value]
listValues v0 = do
  v <- forceV v0
  case v of
    VRec "Cons" ((_, h) : (_, t) : _) -> do
      h' <- forceV h
      (h' :) <$> listValues t
    _ -> pure []

packOne :: PrimM m => PackFmt -> Value -> m B.Builder
packOne f v = case f of
  PackFloat w | isNumeric v -> pure (if w == 4 then B.word32LE (castFloatToWord32 (toFloat32 v))
                                     else B.word64LE (castDoubleToWord64 (toDouble v)))
  PackInt w signed | Just n <- intOf v ->
    let bits = 8 * w
        (lo, hi) = if signed then (negate (2 ^ (bits - 1)), 2 ^ (bits - 1) - 1) else (0, 2 ^ bits - 1)
    in if n < lo || n > hi
         then failV (T.concat ["pack: ", T.pack (show n), " does not fit in ", fmtName f])
         else let u = fromInteger (n `mod` (2 ^ bits)) :: Word64
              in pure (mconcat [ B.word8 (fromIntegral (u `div` (256 ^ k))) | k <- [0 .. w - 1] ])
  _ -> failV (T.concat ["type error: pack ", fmtName f, " expects "
                       , case f of { PackFloat _ -> "numbers"; _ -> "Ints" }, ", got ", typeName v])

-- | The value at byte offset o (in range)
unpackOne :: PackFmt -> BS.ByteString -> Int -> Value
unpackOne f s o =
  let w = fmtWidth f
      u = foldr (\k acc -> acc * 256 + fromIntegral (BS.index s (o + k))) 0 [0 .. w - 1] :: Word64
  in case f of
       PackFloat 4 -> VFloat (float2Double (castWord32ToFloat (fromIntegral u)))
       PackFloat _ -> VFloat (castWord64ToDouble u)
       PackInt _ signed ->
         let n = toInteger u
             bits = 8 * w
         in VInt (if signed && n >= 2 ^ (bits - 1) then n - 2 ^ bits else n)

joinParts :: PrimM m => Value -> m [BS.ByteString]
joinParts v0 = do
  v <- forceV v0
  case v of
    VRec "Cons" ((_, h) : (_, t) : _) -> do
      s <- expectString "join" h
      (s :) <$> joinParts t
    _ -> pure []

-- | Up to n list elements (forcing tails).
takeList :: PrimM m => Int64 -> Value -> m [Value]
takeList n v0
  | n <= 0 = pure []
  | otherwise = do
      v <- forceV v0
      case v of
        VRec "Cons" ((_, h) : (_, t) : _) -> (h :) <$> takeList (n - 1) t
        _ -> pure []

-- | toInt's string grammar: [+-]?[0-9]+
parseIntStrict :: BS.ByteString -> Maybe Integer
parseIntStrict s = case BC.uncons s of
  Just ('-', r) -> negate <$> digits r
  Just ('+', r) -> digits r
  _ -> digits s
  where
    digits r | not (BS.null r) && BC.all isDigit r = Just (BS.foldl' (\acc c -> acc * 10 + fromIntegral (c - 48)) 0 r)
             | otherwise = Nothing



-- | The message of the last error call: the compile-time evaluator tells
-- the program's own error (error "...") from what it could not evaluate
{-# NOINLINE lastErrorCall #-}
lastErrorCall :: IORef (Maybe Text)
lastErrorCall = unsafePerformIO (newIORef Nothing)
