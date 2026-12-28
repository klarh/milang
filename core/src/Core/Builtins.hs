{-# LANGUAGE OverloadedStrings #-}
-- | The single registry of builtins implemented by the C runtime
-- (runtime/milang_runtime.c).  Both backends and the compile-time name
-- checks derive their tables from this list, so adding a runtime primitive
-- means adding one line here plus its C implementation.
module Core.Builtins (runtimeBuiltins, runtimeBuiltinNames, runtimeDirect) where

import Data.Text (Text)
import qualified Data.Set as Set

-- | (milang name, C function implementing it as a curried MiNativeFn).
runtimeBuiltins :: [(Text, String)]
runtimeBuiltins =
  [ ("if",          "mi_builtin_if")
  , ("_truthy",      "mi_builtin_truthy")
  , ("len",         "mi_builtin_len")
  , ("slice",       "mi_builtin_slice")
  , ("indexOf",     "mi_builtin_indexOf")
  , ("split",       "mi_builtin_split")
  , ("_joinStr",    "mi_builtin_joinStr")
  , ("trim",        "mi_builtin_trim")
  , ("toUpper",     "mi_builtin_toUpper")
  , ("toLower",     "mi_builtin_toLower")
  , ("replace",     "mi_builtin_replace")
  , ("toString",    "mi_builtin_toString")
  , ("_toString",   "mi_builtin_toString")
  , ("toInt",       "mi_builtin_toInt")
  , ("toFloat",     "mi_builtin_toFloat")
  , ("float",       "mi_builtin_float")
  , ("round",       "mi_builtin_round")
  , ("floor",       "mi_builtin_floor")
  , ("ceil",        "mi_builtin_ceil")
  , ("fields",      "mi_builtin_fields")
  , ("fieldNames",  "mi_builtin_fieldNames")
  , ("tag",         "mi_builtin_tag")
  , ("typeOf",      "mi_builtin_typeOf")
  , ("pointerType", "mi_builtin_pointerType")
  , ("getField",    "mi_builtin_getField")
  , ("setField",    "mi_builtin_setField")
  , ("gc_manage",   "mi_builtin_gc_manage")
  , ("error",       "mi_builtin_error")
  , ("byteAt",      "mi_builtin_byteAt")
  , ("fromByte",    "mi_builtin_fromByte")
  , ("pack",        "mi_builtin_pack")
  , ("unpack",      "mi_builtin_unpack")
  , ("unpackAt",    "mi_builtin_unpackAt")
  , ("bitAnd",      "mi_builtin_bitAnd")
  , ("bitOr",       "mi_builtin_bitOr")
  , ("bitXor",      "mi_builtin_bitXor")
  , ("_par",        "mi_builtin_par")
  , ("_fmath1",     "mi_builtin_fmath1")
  , ("_fmath2",     "mi_builtin_fmath2")
  , ("__sized_int", "mi_builtin_sized_int")
  , ("__sized_uint","mi_builtin_sized_uint")
  ]

-- | Builtins the code generator calls directly when a call gives all their
-- arguments, instead of applying the curried function an argument at a
-- time: (name, arity, C function). A one-argument builtin's is its curried
-- function itself (called with no environment); the others are the
-- runtime's mi_call_* functions.
runtimeDirect :: [(Text, Int, String)]
runtimeDirect =
  [ (n, 1, c) | (n, c) <- runtimeBuiltins, n `elem` oneArg ] ++
  [ ("slice", 3, "mi_call_slice"), ("indexOf", 2, "mi_call_indexOf")
  , ("split", 2, "mi_call_split"), ("_joinStr", 2, "mi_call_joinStr")
  , ("replace", 3, "mi_call_replace"), ("byteAt", 2, "mi_call_byteAt")
  , ("pack", 2, "mi_call_pack"), ("unpack", 2, "mi_call_unpack"), ("unpackAt", 3, "mi_call_unpackAt")
  , ("getField", 2, "mi_call_getField"), ("setField", 3, "mi_call_setField")
  , ("bitAnd", 2, "mi_call_bitAnd"), ("bitOr", 2, "mi_call_bitOr"), ("bitXor", 2, "mi_call_bitXor")
  , ("_fmath1", 2, "mi_call_fmath1"), ("_fmath2", 3, "mi_call_fmath2") ]
  where
    oneArg = [ "_truthy", "len", "trim", "toUpper", "toLower", "toString", "_toString"
             , "toInt", "toFloat", "float", "round", "floor", "ceil", "fields", "fieldNames"
             , "tag", "typeOf", "pointerType", "fromByte", "error" ]

runtimeBuiltinNames :: Set.Set Text
runtimeBuiltinNames = Set.fromList (map fst runtimeBuiltins)
