{-# LANGUAGE OverloadedStrings #-}
module Core.Prelude (preludeBindings, preludeSrc, ffiNamespace) where

import Data.Text (Text)
import qualified Data.Text as T
import Core.Syntax
import Core.Parser (parseProgram)

-- | The milang prelude as source text. Parsed at compiler startup.
-- | Bootstrap prelude — strict evaluation only (no #/$ quote/splice yet).
preludeSrc :: Text
preludeSrc = T.unlines
  [ "Bool = {True; False}"
  , "List = {Nil; Cons head tail}"
  , "Maybe = {Nothing; Just val}"
  , "Result = {Ok value; Err msg}"
  , "if cond #t #e = (truthy cond) -> 0 = $e; _ = $t"
  -- (a, b), the two evaluated at the same time (they must be pure)
  , "par #a #b = _par ~($a) ~($b)"
  -- falsy: False, Nil, Nothing, any integer 0, 0.0 and "" (the last three
  -- are checked by the _truthy builtin)
  , "truthy val = val -> False = 0; Nil = 0; Nothing = 0; _ = _truthy val"
  -- (True and False as patterns match 1 and 0 too: here, only the constructors)
  , "toString val = val -> True | typeOf val == \"Record\" = \"True\"; False | typeOf val == \"Record\" = \"False\"; Nil = \"[]\"; Nothing = \"Nothing\"; _ = _toString val"
  , "null lst = lst -> Nil = 1; Nothing = 1; _ = 0"
  , "head lst = lst -> Nil = Nothing; Cons h t = Just h"
  , "default d x = x -> Nil = d; Cons h t = h; Nothing = d; Just v = v"
  , "tail lst = lst -> Nil = Nothing; Cons h t = Just t"
  , "fold f acc x = x -> Nil = acc; Cons h t = fold f (f acc h) t; Nothing = acc; Just v = f acc v"
  , "map f x = x -> Nothing = Nothing; Just v = Just (f v); _ = reverse (fold (\\acc el -> Cons (f el) acc) [] x)"
  , "filter f x = x -> Nothing = Nothing; Just v = if (f v) (Just v) Nothing; _ = reverse (fold (\\acc el -> if (f el) (Cons el acc) acc) [] x)"
  , "concat a b = a -> Nil = b; Nothing = b; Just v = Just v; _ = fold (\\acc el -> Cons el acc) b (reverse a)"
  , "sum lst = fold (\\acc x -> acc + x) 0 lst"
  , "any f x = fold (\\acc v -> if (f v) 1 acc) 0 x"
  , "all f x = fold (\\acc v -> if (f v) acc 0) 1 x"
  , "range start end = _range_acc start end []"
  , "_range_acc start end acc = if (start >= end) acc (_range_acc start (end - 1) (Cons (end - 1) acc))"
  , "reverse lst = fold (\\acc x -> Cons x acc) [] lst"
  , "_foldRange f acc i end = if (i >= end) acc (_foldRange f (f acc i) (i + 1) end)"
  , "join sep lst = _joinStr sep lst"
  , "not x = if x 0 1"
  , "(|>) x f = f x"
  , "(>>) f g x = g (f x)"
  , "(<<) f g x = f (g x)"
  , "(&&) a #b = if a ($b) 0"
  , "(||) a #b = if a 1 ($b)"
  -- Type aliases
  , "Int = Int' 0"
  , "UInt = UInt' 0"
  , "Float = Float' 64"
  , "Byte = UInt' 8"
  -- Trait annotations
  , "console :~ [console]"
  , "io :~ [console]"
  , "fs :~ [fs.read, fs.write]"
  , "process :~ [process]"
  , "env :~ [env]"
  -- IO function trait annotations (so rebound names keep effect tracking)
  , "println :~ [console]"
  , "print :~ [console]"
  , "readLine :~ [console]"
  , "eprintln :~ [console]"
  , "eprint :~ [console]"
  -- Primitive type annotations
  , "error :: Str : a"
  , "byteAt :: Str : Num : Maybe"
  , "fromByte :: Num : Str"
  , "pack :: Str : List : Str"
  , "unpack :: Str : Str : List"
  , "unpackAt :: Str : Str : Num : Maybe"
  , "bitAnd :: Int : Int : Int"
  , "bitOr :: Int : Int : Int"
  , "bitXor :: Int : Int : Int"
  -- Math type annotations
  , "float :: Int : Float"
  , "toInt :: a : Maybe"
  , "toFloat :: a : Maybe"
  , "round :: Float : Int"
  , "floor :: Float : Int"
  , "ceil :: Float : Int"
  -- Type annotations for prelude functions
  , "toString :: a : Str"
  , "truthy :: a : Num"
  , "null :: List : Num"
  , "null :: Maybe : Num"
  , "len :: a : Num"
  , "head :: List : Maybe"
  , "default :: a : List : a"
  , "default :: a : Maybe : a"
  , "tail :: List : Maybe"
  , "fold :: (a : b : a) : a : List : a"
  , "fold :: (a : b : a) : a : Maybe : a"
  , "map :: (a : b) : List : List"
  , "map :: (a : b) : Maybe : Maybe"
  , "filter :: (a : Num) : List : List"
  , "filter :: (a : Num) : Maybe : Maybe"
  , "concat :: List : List : List"
  , "concat :: Maybe : Maybe : Maybe"
  , "sum :: List : Num"
  , "any :: (a : Num) : List : Num"
  , "any :: (a : Num) : Maybe : Num"
  , "all :: (a : Num) : List : Num"
  , "all :: (a : Num) : Maybe : Num"
  , "range :: Num : Num : List"
  , "reverse :: List : List"
  , "join :: Str : List : Str"
  , "not :: a : Num"
  -- IO function types
  , "println :: a : Num"
  , "print :: a : Num"
  -- Operator types
  , "(+) :: a : a : a"
  , "(-) :: a : a : a"
  , "(*) :: a : a : a"
  , "(/) :: a : a : a"
  , "(%) :: Int : Int : Int"
  , "(**) :: a : Int : a"
  , "(==) :: a : a : Int"
  , "(/=) :: a : a : Int"
  , "(<) :: a : a : Int"
  , "(>) :: a : a : Int"
  , "(<=) :: a : a : Int"
  , "(>=) :: a : a : Int"
  , "(|>) :: a : (a : b) : b"
  , "(>>) :: (a : b) : (b : c) : a : c"
  , "(<<) :: (b : c) : (a : b) : a : c"
  , "(&&) :: a : a : Num"
  , "(||) :: a : a : Num"
  -- Quoted-AST constructors (metaprogramming)
  , "__AstNode = {App fn arg; Var name; Lam param body}"
  -- Block-to-list collector
  , "values #block = _collect_go block.fields"
  , "_collect_go fields = reverse (_collect_acc fields [])"
  , "_collect_acc fields acc = fields -> Nil = acc; Cons field rest = _collect_acc rest (Cons ($field.val) acc)"
  ]

-- | FFI descriptor builder functions for the C backend.
-- These are exposed as the 'ffi' object passed to import' annotate functions.
ffiFunctions :: Text
ffiFunctions = T.unlines
  [ "struct name = (_ffi = \"struct\"; name = name; fields = [])"
  , "field name ctype desc = desc <- (fields = Cons (head = (name = name; ctype = ctype); tail = desc.fields))"
  , "out func = (_ffi = \"out\"; func = func; params = [])"
  , "param index ctype desc = desc <- (params = Cons (head = (index = index; ctype = ctype); tail = desc.params))"
  , "opaque name = (_ffi = \"opaque\"; name = name; accessors = [])"
  , "accessor path ctype desc = desc <- (accessors = Cons (head = (name = path; ctype = ctype); tail = desc.accessors))"
  , "include path desc = desc <- (include = path)"
  , "bytes func lenIndex = (_ffi = \"bytes\"; func = func; len = lenIndex; free = \"\"; params = [])"
  , "free fname desc = desc <- (free = fname)"
  , "nonnull func = (_ffi = \"nonnull\"; func = func)"
  ]

-- | Build the ffi namespace for the C backend.
ffiNamespace :: Expr
ffiNamespace = case parseProgram "<ffi>" ffiFunctions of
  Right (Namespace bs) -> Namespace bs
  Right _  -> error "ffi functions did not parse as Namespace"
  Left err -> error $ "ffi parse error: " ++ show err

-- | Parse the prelude source into bindings.
preludeBindings :: [Binding]
preludeBindings = case parseProgram "<prelude>" preludeSrc of
  Right (Namespace bs) -> bs
  Right _  -> error "prelude did not parse as Namespace"
  Left err -> error $ "prelude parse error: " ++ show err
