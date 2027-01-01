{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
module Core.Syntax where

import GHC.Generics (Generic)
import Data.Char (isDigit)
import Data.Text (Text)
import qualified Data.Text as T
import Data.List (intercalate)

-- | Source position for error reporting
data SrcPos = SrcPos
  { srcFile :: !String
  , srcLine :: !Int
  , srcCol  :: !Int
  } deriving (Show, Eq, Ord, Generic)

prettySrcPos :: SrcPos -> String
prettySrcPos (SrcPos f l c) = f ++ ":" ++ show l ++ ":" ++ show c

-- | Annotation domain — the key architectural concept.
-- Each binding belongs to exactly one domain. The reducer dispatches
-- on this tag to apply domain-specific reduction rules.
data Domain
  = Value       -- name = expr        (eager value binding)
  | Lazy        -- name := expr       (deferred/thunk binding)
  | Type        -- name :: expr       (type constraint)
  | Trait       -- name :~ expr       (effect/capability annotation)
  | Doc         -- name :? expr       (documentation)
  | Parse       -- (op) :! expr       (operator precedence/associativity)
  deriving (Show, Eq, Ord, Generic)

-- | Core expression type — both AST and value representation.
-- After partial evaluation, fully-reduced nodes are literals/records;
-- residual nodes are operations that couldn't be resolved at compile time.
data Expr
  = IntLit !Integer
  | FloatLit !Double
  | SizedInt !Integer !Integer !Bool  -- value, bit width, isSigned
  | SizedFloat !Double !Integer       -- value, bit width
  | StringLit !Text
  | Name !Text
  | BinOp !Text Expr Expr
  | App Expr Expr
  | Lam !Text Expr              -- \x -> body (single-param lambda)
  | Record !Text [Binding]      -- Tag { bindings } or anonymous { bindings }
  | FieldAccess Expr !Text      -- expr.field
  | Namespace [Binding]         -- top-level or scoped block of bindings
  | Case Expr [Alt]             -- expr -> { pat = body; ... }
  | Thunk Expr                  -- ~expr: deferred evaluation
  | ListLit [Expr]              -- [a, b, c]
  | With Expr [Binding]         -- expr <- { bindings } (record update)
  | Import !Text                -- import "path": file import
  | Quote Expr                  -- #expr: reify syntax as data (AST records)
  | Splice Expr                 -- $expr: interpret data as syntax and reduce
  | CFunction !Text !Text CType [CType] !Bool  -- header, C name, return type, param types, standard import flag
  | Builtin !Text               -- resolved builtin reference (unshadowable)
  | Error !Text                 -- reduction error (type error, trait violation, etc.)
  deriving (Show, Eq, Ord, Generic)

-- | C type representation for FFI
-- CInt/CUInt carry bit width (8, 16, 32, 64) for correct struct layout and casts
-- CLong/CULong emit 'long'/'unsigned long' in C (platform-dependent width)
data CType = CInt !Int | CUInt !Int | CLong | CULong | CFloat | CFloat32 | CString | CVoid | CPtr Text | COut CType
           | CStruct Text [(Text, CType)]
           | CStructPtr Text [(Text, CType)]  -- pointer to struct (record → &struct)
           | CCallback CType [CType]  -- return type, parameter types
           | CBytes !Int !Text   -- returned pointer to bytes whose length C writes
                                 -- through parameter N (a CLenOut); the C function
                                 -- to free the pointer with afterwards ("" = none)
           | CLenOut Text        -- out-parameter receiving a length (pointee type),
                                 -- not part of the result
           | CStrNonNull         -- returned char* as a Str (NULL becomes "")
  deriving (Show, Eq, Ord, Generic)

-- | A binding in any domain. The domain tag determines how the
-- reducer processes it.
data Binding = Binding
  { bindDomain :: !Domain
  , bindName   :: !Text
  , bindParams :: ![Text]       -- f x y = ... → params = [x, y]
  , bindBody   :: Expr
  , bindPos    :: !(Maybe SrcPos)
  } deriving (Show, Eq, Ord, Generic)

-- | Get the binding name of a lambda parameter (strips # for quoted params)
lamParamName :: Text -> Text
lamParamName p = case T.stripPrefix "#" p of
  Just p' -> p'
  Nothing -> p

-- | Check if a lambda parameter is a quoted (auto-quote) parameter
isQuotedParam :: Text -> Bool
isQuotedParam = T.isPrefixOf "#"

-- | Convenience: make a simple value binding
mkBind :: Text -> Expr -> Binding
mkBind name body = Binding Value name [] body Nothing

-- | Convenience: make a function binding
mkFun :: Text -> [Text] -> Expr -> Binding
mkFun name params body = Binding Value name params body Nothing

-- | Pattern for case/destructuring
data Pat
  = PVar !Text               -- x (binds anything)
  | PLit Expr                -- literal match
  | PRec !Text [(Text, Pat)] -- Tag { field = pat, ... }
  | PList [Pat] (Maybe Text) -- [a, b] or [a, ...rest]
  | PWild                    -- _ (match anything, don't bind)
  deriving (Show, Eq, Ord, Generic)

-- | Case alternative
data Alt = Alt
  { altPat   :: Pat
  , altGuard :: Maybe Expr
  , altBody  :: Expr
  } deriving (Show, Eq, Ord, Generic)

-- | Immediate subexpressions (binding bodies, case guards and bodies, ...).
exprChildren :: Expr -> [Expr]
exprChildren (BinOp _ l r) = [l, r]
exprChildren (App f x) = [f, x]
exprChildren (Lam _ b) = [b]
exprChildren (Record _ bs) = map bindBody bs
exprChildren (FieldAccess e _) = [e]
exprChildren (Namespace bs) = map bindBody bs
exprChildren (Case sc alts) = sc : concat [maybe [] pure g ++ [b] | Alt _ g b <- alts]
exprChildren (Thunk e) = [e]
exprChildren (ListLit es) = es
exprChildren (With e bs) = e : map bindBody bs
exprChildren (Quote e) = [e]
exprChildren (Splice e) = [e]
exprChildren _ = []

-- | A call of an extended operator whose extension leaves numbers to the
-- primitive: _opOr "op" g l r is the primitive op of l and r when both
-- are numbers, otherwise g l r
opOrView :: Expr -> Maybe (Text, Expr, Expr, Expr)
opOrView (App (App (App (App (Builtin "_opOr") (StringLit op)) g) l) r) = Just (op, g, l, r)
opOrView _ = Nothing

-- | The _opOr calls in e as the primitive operator (for code whose
-- operands are known to be numbers)
opOrToBinOp :: Expr -> Expr
opOrToBinOp e = case opOrView e of
  Just (op, _, l, r) -> BinOp op (opOrToBinOp l) (opOrToBinOp r)
  Nothing -> mapChildren opOrToBinOp e

-- | An expression with f applied to each of its children (exprChildren's)
mapChildren :: (Expr -> Expr) -> Expr -> Expr
mapChildren f e = case e of
  BinOp op l r -> BinOp op (f l) (f r)
  App g x -> App (f g) (f x)
  Lam p b -> Lam p (f b)
  Record t bs -> Record t (map onBind bs)
  FieldAccess x n -> FieldAccess (f x) n
  Namespace bs -> Namespace (map onBind bs)
  Case sc alts -> Case (f sc) [Alt p (fmap f g) (f b) | Alt p g b <- alts]
  Thunk x -> Thunk (f x)
  ListLit es -> ListLit (map f es)
  With x bs -> With (f x) (map onBind bs)
  Quote x -> Quote (f x)
  Splice x -> Splice (f x)
  _ -> e
  where onBind b = b { bindBody = f (bindBody b) }

-- ── Pretty printing ───────────────────────────────────────────────

prettyExpr :: Int -> Expr -> String
prettyExpr _ (IntLit n)      = show n
prettyExpr _ (FloatLit d)    = show d
prettyExpr _ (SizedInt n w s) = show n ++ " :: " ++ (if s then "Int' " else "UInt' ") ++ show w
prettyExpr _ (SizedFloat d w) = show d ++ " :: Float' " ++ show w
prettyExpr _ (StringLit s)   = show s
prettyExpr _ (Name n)        = T.unpack n
prettyExpr i (BinOp op l r)  =
  "(" ++ prettyExpr i l ++ " " ++ T.unpack op ++ " " ++ prettyExpr i r ++ ")"
prettyExpr i (App f x)       =
  "(" ++ prettyExpr i f ++ " " ++ prettyExpr i x ++ ")"
prettyExpr i (Lam p b)       =
  "(\\" ++ T.unpack p ++ " -> " ++ prettyExpr i b ++ ")"
prettyExpr i e@(Record tag bs)
  -- (a list whose cells are all known: as written, [a, b])
  | Just xs <- consList e = "[" ++ intercalate ", " (map (prettyExpr i) xs) ++ "]"
  | otherwise = (if T.null tag then "" else T.unpack tag ++ " ") ++ "(" ++ prettyBindings i bs ++ ")"
  where
    consList (Record "Nil" []) = Just []
    consList (Record "Cons" [Binding _ "head" [] h _, Binding _ "tail" [] t _]) = (h :) <$> consList t
    consList _ = Nothing
prettyExpr i (FieldAccess e f) =
  prettyExpr i e ++ "." ++ T.unpack f
prettyExpr i (Namespace bs)  =
  "{\n" ++ prettyBindings (i+2) bs ++ "\n" ++ replicate i ' ' ++ "}"
prettyExpr i (Case e alts)   =
  prettyExpr i e ++ " ->\n" ++
  concatMap (\a -> replicate (i+2) ' ' ++ prettyAlt (i+2) a ++ "\n") alts
prettyExpr i (Thunk e)       = "~(" ++ prettyExpr i e ++ ")"
prettyExpr i (ListLit es)    = "[" ++ intercalate ", " (map (prettyExpr i) es) ++ "]"
prettyExpr i (With e bs)     =
  "{" ++ prettyBindings i bs ++ replicate i ' ' ++ prettyExpr i e ++ "}"
prettyExpr _ (Import path)   = "import \"" ++ T.unpack path ++ "\""
prettyExpr i (Quote e)       = "#(" ++ prettyExpr i e ++ ")"
prettyExpr i (Splice e)      = "$(" ++ prettyExpr i e ++ ")"
prettyExpr _ (CFunction _ n _ _ _) = "<cfun:" ++ T.unpack n ++ ">"
prettyExpr _ (Builtin n)     = "<builtin:" ++ T.unpack n ++ ">"
prettyExpr _ (Error msg)     = "<error: " ++ T.unpack msg ++ ">"

prettyBindings :: Int -> [Binding] -> String
prettyBindings i = concatMap (\b -> replicate i ' ' ++ prettyBinding i b ++ "\n")

prettyBinding :: Int -> Binding -> String
prettyBinding i (Binding dom n ps body _) =
  let op = case dom of
        Value -> " = "
        Lazy  -> " := "
        Type  -> " :: "
        Trait -> " :~ "
        Doc   -> " :? "
        Parse -> " :! "
  in T.unpack n ++ concatMap ((" " ++) . T.unpack) ps ++ op ++ prettyExpr i body

prettyAlt :: Int -> Alt -> String
prettyAlt i (Alt p mg b) =
  let guardStr = case mg of
        Nothing -> ""
        Just g  -> " | " ++ prettyExpr i g
  in prettyPat p ++ guardStr ++ " = " ++ prettyExpr i b

prettyPat :: Pat -> String
prettyPat (PVar v)     = T.unpack v
prettyPat (PLit e)     = prettyExpr 0 e
prettyPat (PRec t fs)  =
  T.unpack t ++ " {" ++
  unwords [T.unpack f ++ " = " ++ prettyPat p | (f,p) <- fs] ++ "}"
prettyPat (PList ps mrest) =
  "[" ++ intercalate ", " (map prettyPat ps) ++
  maybe "" (\r -> ", ..." ++ T.unpack r) mrest ++ "]"
prettyPat PWild        = "_"

-- | Strip the shadow-protection prefix (_S<hash>_) from a name, if present.
-- This allows builtins (tryBuiltin1) to fire for shadow-protected names.
stripShadowPrefix :: Text -> Text
stripShadowPrefix n
  | Just rest <- T.stripPrefix "_S" n
  , (digits, withUnderscore) <- T.span isDigit rest
  , not (T.null digits)
  , Just stripped <- T.stripPrefix "_" withUnderscore
  = stripped
  | otherwise = n

-- | Recognise `if` after the prelude's `truthy` is inlined:
--   (truthy c) -> 0 = else; _ = then
-- with truthy's cases [False, Nil, Nothing -> 0; v -> _truthy v], possibly
-- inside a block binding the condition.  Returns (condition, then, else);
-- backends compile it as one truthiness test (mi_truthy / Prim.truthy).
isIfCase :: Expr -> [Alt] -> Maybe (Expr, Expr, Expr)
isIfCase scrut [Alt (PLit (IntLit 0)) Nothing elseBr, Alt PWild Nothing thenBr] = case scrut of
  Case c alts | truthyAlts alts -> Just (c, thenBr, elseBr)
  With (Case c alts) bs | truthyAlts alts -> Just (With c bs, thenBr, elseBr)
  _ -> Nothing
  where
    truthyAlts [ Alt (PRec "False" []) Nothing (IntLit 0)
               , Alt (PRec "Nil" []) Nothing (IntLit 0)
               , Alt (PRec "Nothing" []) Nothing (IntLit 0)
               , Alt p Nothing (App t arg) ] = isTruthyFn t && boundBy p arg
    truthyAlts _ = False
    isTruthyFn (Builtin "_truthy") = True
    isTruthyFn (Name n) = stripShadowPrefix n == "_truthy"
    isTruthyFn _ = False
    boundBy (PVar v) (Name a) = v == a
    boundBy _ _ = False
isIfCase _ _ = Nothing
