{-# LANGUAGE OverloadedStrings #-}
-- | The single registry of builtins implemented by the C runtime
-- (runtime/milang_runtime.c).  Both backends and the compile-time name
-- checks derive their tables from this list, so adding a runtime primitive
-- means adding one line here plus its C implementation.
module Core.Builtins (runtimeBuiltins, runtimeBuiltinNames) where

import Data.Text (Text)
import qualified Data.Set as Set

-- | (milang name, C function implementing it as a curried MiNativeFn).
runtimeBuiltins :: [(Text, String)]
runtimeBuiltins =
  [ ("if",          "mi_builtin_if")
  , ("_truthy",      "mi_builtin_truthy")
  , ("strlen",      "mi_builtin_len")
  , ("len",         "mi_builtin_len")
  , ("charAt",      "mi_builtin_charAt")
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
  , ("bitAnd",      "mi_builtin_bitAnd")
  , ("bitOr",       "mi_builtin_bitOr")
  , ("bitXor",      "mi_builtin_bitXor")
  , ("_fmath1",     "mi_builtin_fmath1")
  , ("_fmath2",     "mi_builtin_fmath2")
  , ("__sized_int", "mi_builtin_sized_int")
  , ("__sized_uint","mi_builtin_sized_uint")
  ]

runtimeBuiltinNames :: Set.Set Text
runtimeBuiltinNames = Set.fromList (map fst runtimeBuiltins)
