[Header 1 ("type-annotations-", [], []) [Str "Type Annotations (", Code ("", [], []) "::", Str ")"], Para [Str "Type annotations in milang are optional — the compiler infers types. When you do annotate, you use the ", Code ("", [], []) "::", Str " domain to attach a type expression to a binding. Annotations are separate lines that merge with the corresponding value binding."], Header 2 ("syntax", ["unnumbered", "unlisted"], []) [Str "Syntax"], CodeBlock ("", ["milang"], []) "name :: typeExpr
name args = body
", Para [Str "Inside a type expression, ", Code ("", [], []) ":", Str " means \"function type\" and is right-associative. So ", Code ("", [], []) "Num : Num : Num", Str " means \"a function that takes a ", Code ("", [], []) "Num", Str ", then a ", Code ("", [], []) "Num", Str ", and returns a ", Code ("", [], []) "Num", Str ".\""], Header 2 ("primitive-types", ["unnumbered", "unlisted"], []) [Str "Primitive Types"], Table ("", [], []) (Caption Nothing []) [(AlignDefault, ColWidthDefault), (AlignDefault, ColWidthDefault)] (TableHead ("", [], []) [Row ("", [], []) [Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Str "Type"]], Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Str "Description"]]]]) [(TableBody ("", [], []) (RowHeadColumns 0) [] [Row ("", [], []) [Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "Num"]], Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Str "Alias for ", Code ("", [], []) "Int", Str " (backward compatibility)"]]], Row ("", [], []) [Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "Int"]], Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Str "Arbitrary-precision signed integer (alias for ", Code ("", [], []) "Int' 0", Str ")"]]], Row ("", [], []) [Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "UInt"]], Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Str "Arbitrary-precision unsigned integer (alias for ", Code ("", [], []) "UInt' 0", Str ")"]]], Row ("", [], []) [Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "Float"]], Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Str "64-bit floating-point (alias for ", Code ("", [], []) "Float' 64", Str ")"]]], Row ("", [], []) [Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "Byte"]], Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Str "Unsigned 8-bit integer (alias for ", Code ("", [], []) "UInt' 8", Str ")"]]], Row ("", [], []) [Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "Str"]], Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Str "String"]]], Row ("", [], []) [Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "List"]], Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Str "Linked list (Cons/", Code ("", [], []) "Nil", Str ")"]]]])] (TableFoot ("", [], []) []), Header 3 ("sized-numeric-types", ["unnumbered", "unlisted"], []) [Str "Sized Numeric Types"], Para [Str "The constructors ", Code ("", [], []) "Int'", Str ", ", Code ("", [], []) "UInt'", Str ", and ", Code ("", [], []) "Float'", Str " take a compile-time bit width", SoftBreak, Str "and serve as both ", Strong [Str "type annotations"], Str " and ", Strong [Str "value constructors"], Str ":"], CodeBlock ("", ["milang"], []) "-- as type annotations
add8 :: Int' 8 : Int' 8 : Int' 8
add8 a b = a + b

-- as value constructors
x = Int' 8 42      -- signed 8-bit integer with value 42
y = UInt' 16 1000   -- unsigned 16-bit integer
z = Int 42          -- arbitrary-precision integer (Int = Int' 0)
", Para [Str "The prelude defines convenient aliases (you can define your own too):"], CodeBlock ("", ["milang"], []) "Int = Int' 0       -- arbitrary precision (default)
UInt = UInt' 0     -- arbitrary precision unsigned
Float = Float' 64  -- double-precision float
Byte = UInt' 8     -- unsigned byte

Short = Int' 16    -- custom alias example
Word = UInt' 32
", Header 4 ("arbitrary-precision-width--0", ["unnumbered", "unlisted"], []) [Str "Arbitrary Precision (width = 0)"], Para [Str "When the width is 0, the integer has ", Strong [Str "arbitrary precision"], Str " — it will never", SoftBreak, Str "overflow. Small values are stored inline as 64-bit integers for performance;", SoftBreak, Str "on overflow, values automatically promote to heap-allocated bignums:"], CodeBlock ("", ["milang"], []) "a = 2 ** 100   -- 1267650600228229401496703205376 (auto-promoted bignum)
b = 9223372036854775807 + 1  -- 9223372036854775808 (overflow → bignum)
c = 42 + 1     -- 43 (stays as int64, no overhead)
", Para [Str "All integer arithmetic (including bare literals) automatically detects overflow", SoftBreak, Str "and promotes to bignums. Since ", Code ("", [], []) "Int = Int' 0", Str " and ", Code ("", [], []) "UInt = UInt' 0", Str ", arbitrary", SoftBreak, Str "precision is the default."], Header 4 ("fixed-width-integers-width--0", ["unnumbered", "unlisted"], []) [Str "Fixed-Width Integers (width > 0)"], BulletList [[Para [Str "Signed integers (", Code ("", [], []) "Int' n", Str ") use two's-complement wrapping: arithmetic is", SoftBreak, Str "performed modulo 2^n with results in ", Str "[", Str "-2^(n-1), 2^(n-1)-1", Str "]", Str "."]], [Para [Str "Unsigned integers (", Code ("", [], []) "UInt' n", Str ") are arithmetic modulo 2^n with values in", SoftBreak, Str "[", Str "0, 2^n-1", Str "]", Str ". Mixing signed and unsigned operands promotes to the wider width;", SoftBreak, Str "if any operand is unsigned, the result is unsigned."]], [Para [Str "Floating-point types (", Code ("", [], []) "Float' 32", Str ", ", Code ("", [], []) "Float' 64", Str ") correspond to IEEE", SoftBreak, Str "single- and double-precision. Mixed-width float arithmetic promotes to the", SoftBreak, Str "wider precision."]]], Header 4 ("promotion-rules", ["unnumbered", "unlisted"], []) [Str "Promotion Rules"], BulletList [[Plain [Str "Result width is the maximum of the operand widths."]], [Plain [Str "Mixed signed/unsigned uses the unsigned interpretation at the promoted width."]], [Plain [Str "Arithmetic between arbitrary-precision and fixed-width uses arbitrary", SoftBreak, Str "precision for the result."]], [Plain [Str "Fixed-width clamping happens both at compile time (Haskell partial evaluator)", SoftBreak, Str "and at runtime (C runtime), ensuring consistent behavior."]]], Header 4 ("practical-notes", ["unnumbered", "unlisted"], []) [Str "Practical Notes"], BulletList [[Plain [Str "The width argument must be a compile-time constant."]], [Plain [Str "Use fixed widths (", Code ("", [], []) "Int' 8", Str ", ", Code ("", [], []) "Int' 32", Str ", etc.) for FFI interop, binary", SoftBreak, Str "formats, and embedded targets."]], [Plain [Str "Use ", Code ("", [], []) "Int", Str "/", Code ("", [], []) "UInt", Str " (or bare literals) for general-purpose code — overflow is", SoftBreak, Str "handled automatically."]]], Header 2 ("basic-examples", ["unnumbered", "unlisted"], []) [Str "Basic Examples"], CodeBlock ("", ["milang"], []) "double :: Num : Num
double x = x * 2

add :: Num : Num : Num
add a b = a + b

greeting :: Str : Str
greeting name = \"Hello, \" + name

result = add (double 3) 4
message = greeting \"milang\"
", CodeBlock ("", [""], []) "double = <closure>
add = <closure>
greeting = <closure>
result = 10
message = Hello, milang
", Header 2 ("record-types", ["unnumbered", "unlisted"], []) [Str "Record Types"], Para [Str "Record types describe the shape of a record — field names and their types:"], CodeBlock ("", ["milang"], []) "Point :: (x = Num; y = Num)
", Para [Str "You can use a named record type in function signatures:"], CodeBlock ("", ["milang"], []) "Point :: (x = Num; y = Num)

mkPoint :: Num : Num : Point
mkPoint x y = (x = x; y = y)

p = mkPoint 3 4
", CodeBlock ("", [""], []) "mkPoint = <closure>
p = (x = 3; y = 4)
", Header 2 ("polymorphism-type-variables", ["unnumbered", "unlisted"], []) [Str "Polymorphism (Type Variables)"], Para [Str "Any unbound identifier in a type expression is automatically a type variable. There is no ", Code ("", [], []) "forall", Str " keyword — just use lowercase names:"], CodeBlock ("", ["milang"], []) "apply :: (a : b) : a : b
apply f x = f x
", Para [Str "Here ", Code ("", [], []) "a", Str " and ", Code ("", [], []) "b", Str " are type variables. ", Code ("", [], []) "apply", Str " works for any function type ", Code ("", [], []) "a : b", Str " applied to an ", Code ("", [], []) "a", Str ", producing a ", Code ("", [], []) "b", Str "."], CodeBlock ("", ["milang"], []) "apply :: (a : b) : a : b
apply f x = f x

double x = x * 2
result = apply double 21
", CodeBlock ("", [""], []) "apply = <closure>
double = <closure>
result = 42
", Header 2 ("adt-types", ["unnumbered", "unlisted"], []) [Str "ADT Types"], Para [Str "You can annotate functions that operate on algebraic data types:"], CodeBlock ("", ["milang"], []) "Shape = {Circle radius; Rect width height}

area :: Shape : Num
area s = s ->
  Circle = 3 * s.radius * s.radius
  Rect = s.width * s.height

a = area (Circle 5)
b = area (Rect 3 4)
", CodeBlock ("", [""], []) "Shape = _module_ (Circle = <closure>; Rect = <closure>)
Circle = <closure>
Rect = <closure>
area = <closure>
a = 75
b = 12
", Header 2 ("the-dual-meaning-of-", ["unnumbered", "unlisted"], []) [Str "The Dual Meaning of ", Code ("", [], []) ":"], Para [Str "The ", Code ("", [], []) ":", Str " symbol is overloaded depending on context:"], BulletList [[Plain [Strong [Str "Value domain:"], Str " cons operator — ", Code ("", [], []) "1 : [2, 3]", Str " builds a list"]], [Plain [Strong [Str "Type domain:"], Str " function arrow — ", Code ("", [], []) "Num : Num : Num", Str " describes a function"]]], Para [Str "This works because ", Code ("", [], []) "::", Str " on its own line clearly marks the boundary between value code and type code. There is never ambiguity."], Header 2 ("type-checking-behavior", ["unnumbered", "unlisted"], []) [Str "Type Checking Behavior"], Para [Str "The type checker is bidirectional: it pushes ", Code ("", [], []) "::", Str " annotations downward and infers types bottom-up. Type errors are reported as errors. Checking is structural — records match by shape (field names and types), not by name. Any record with the right ", Code ("", [], []) "fields", Str " satisfies a record type."], Header 2 ("additive-type-annotations-ad-hoc-polymorphism", ["unnumbered", "unlisted"], []) [Str "Additive Type Annotations (Ad-Hoc Polymorphism)"], Para [Str "Multiple ", Code ("", [], []) "::", Str " annotations on the same binding declare an overloaded function. The type checker tries each annotation and succeeds if ", Strong [Str "any"], Str " of them match the actual usage:"], CodeBlock ("", ["milang"], []) "map :: (a : b) : List : List
map :: (a : b) : Maybe : Maybe
map f xs = ...
", Para [Str "This lets a single function work across different types without a trait system. The prelude uses additive annotations for functions like ", Code ("", [], []) "map", Str ", ", Code ("", [], []) "fold", Str ", ", Code ("", [], []) "filter", Str ", and ", Code ("", [], []) "concat", Str " so they work on both ", Code ("", [], []) "List", Str " and ", Code ("", [], []) "Maybe", Str " values."], Para [Str "Additive annotations are purely additive — each ", Code ("", [], []) "::", Str " line adds an alternative, it never replaces a previous one. This is useful for extending prelude functions in your own code:"], CodeBlock ("", ["milang"], []) "-- Add a new overload for map on a custom type
map :: (a : b) : MyContainer : MyContainer
"]