[Header 1 ("scopes--bindings", [], []) [Str "Scopes & Bindings"], Para [Str "Scopes are the backbone of milang's structure. Every indented block and every", SoftBreak, Str "pair of braces creates a new scope with its own bindings. Braces are the", SoftBreak, Str "one-line form of an indented block; parentheses, by contrast, hold data", SoftBreak, Str "(see ", Link ("", [], []) [Str "Records"] ("/home/runner/work/milang/milang/docs-out/pandoc/single/src/language/records.md#records--adts", ""), Str ")."], Header 2 ("basic-bindings", ["unnumbered", "unlisted"], []) [Str "Basic Bindings"], CodeBlock ("", ["milang"], []) "name = expr            -- eager binding
name := expr           -- lazy binding (thunk, evaluated at most once)
name params = expr     -- function binding
", CodeBlock ("", ["milang"], []) "x = 42
double x = x * 2
result = double x
", CodeBlock ("", [""], []) "x = 42
double = <closure>
result = 84
", Header 2 ("indentation-sensitive-scoping", ["unnumbered", "unlisted"], []) [Str "Indentation-Sensitive Scoping"], Para [Str "Indented lines beneath a binding form a scope. There are two modes depending", SoftBreak, Str "on whether an explicit result expression appears after ", Code ("", [], []) "=", Str "."], Header 3 ("explicit-body", ["unnumbered", "unlisted"], []) [Str "Explicit Body"], Para [Str "When a binding has an expression directly after ", Code ("", [], []) "=", Str ", that expression is the", SoftBreak, Str "scope's return value. The indented children are local definitions visible only", SoftBreak, Str "inside that scope:"], CodeBlock ("", ["milang"], []) "compute x = result
  doubled = x * 2
  result = doubled + 1
a = compute 7
", CodeBlock ("", [""], []) "compute = <closure>
a = 15
", Para [Str "Here ", Code ("", [], []) "doubled", Str " and ", Code ("", [], []) "result", Str " are local to ", Code ("", [], []) "compute", Str ". The value of ", Code ("", [], []) "compute 7", SoftBreak, Str "is the expression after ", Code ("", [], []) "=", Str ", which is ", Code ("", [], []) "result", Str " (15)."], Header 3 ("implicit-record-scope-as-record", ["unnumbered", "unlisted"], []) [Str "Implicit Record (Scope-as-Record)"], Para [Str "When a binding has ", Strong [Str "no"], Str " expression after ", Code ("", [], []) "=", Str " — only indented children — the", SoftBreak, Str "named bindings are collected into a record and returned automatically:"], CodeBlock ("", ["milang"], []) "makeVec x y =
  sum = x + y
  product = x * y
v = makeVec 3 4
", CodeBlock ("", [""], []) "makeVec = <closure>
v = (sum = 7; product = 12)
", Para [Code ("", [], []) "makeVec 3 4", Str " returns ", Code ("", [], []) "(sum = 7; product = 12)", Str ". This is milang's lightweight", SoftBreak, Str "alternative to explicit record construction."], Header 2 ("inner-scopes-shadow-outer-names", ["unnumbered", "unlisted"], []) [Str "Inner Scopes Shadow Outer Names"], Para [Str "A binding in an inner scope shadows any identically-named binding from an", SoftBreak, Str "enclosing scope. The outer binding is unaffected:"], CodeBlock ("", ["milang"], []) "x = 10
f = result
  x = 99
  result = x + 1
outer = x
inner = f
", CodeBlock ("", [""], []) "x = 10
f = 100
outer = 10
inner = 100
", Header 2 ("defining-a-value-again", ["unnumbered", "unlisted"], []) [Str "Defining a Value Again"], Para [Str "In a block, a value (a binding without parameters that is not a function)", SoftBreak, Str "can be defined again. The new definition is in scope from that line on: the", SoftBreak, Str "lines before it, and its own right-hand side, see the one before. This is", SoftBreak, Str "how a value is stepped along, as a mutable variable would be elsewhere:"], CodeBlock ("", ["milang"], []) "f k =
  acc = k
  acc = acc + 1
  seen = acc * 10
  acc = acc * 2
  seen + acc
r = f 3
", CodeBlock ("", [""], []) "f = <closure>
r = 48
", Para [Code ("", [], []) "r", Str " is ", Code ("", [], []) "40 + 8", Str ": ", Code ("", [], []) "seen", Str " sees the second ", Code ("", [], []) "acc", Str ", 4, and the result the last,", SoftBreak, Str "8. It works the same whether the values are known at compile time or", SoftBreak, Str "computed when the program runs, and for values from effects", SoftBreak, Str "(", Code ("", [], []) "line = world.io.readLine \"\"", Str " twice reads two lines). A block used as a", SoftBreak, Str "record has each name's last value."], Para [Str "Functions are different: a block's definitions of a function are one", SoftBreak, Str "function, extended by each ", Code ("", [], []) "->", Str " match without a catch-all (see", SoftBreak, Link ("", [], []) [Str "Open Function Chaining"] ("/home/runner/work/milang/milang/docs-out/pandoc/single/src/language/open-functions.md#open-function-chaining", ""), Str "), and every use in the block,", SoftBreak, Str "before or after them, is of the whole function. A function's own name in its", SoftBreak, Str "body is the function itself (recursion), and a value's own name on its right", SoftBreak, Str "is the value before it, so ", Code ("", [], []) "acc = acc + 1", Str " steps ", Code ("", [], []) "acc", Str " and is not a loop."], Para [Str "At a file's top level, where the order of definitions does not count, a", SoftBreak, Str "value is defined once: defining it again is an error."], Header 2 ("inline-scopes-braces", ["unnumbered", "unlisted"], []) [Str "Inline Scopes (Braces)"], Para [Str "Braces are an indented block on one line, with ", Code ("", [], []) ";", Str " between its lines. The", SoftBreak, Str "rules are the same: bindings see each other, bare expressions run in order,", SoftBreak, Str "and a final bare expression is the scope's value:"], CodeBlock ("", ["milang"], []) "f x = {doubled = x * 2; doubled + 1}
a = f 7
", CodeBlock ("", [""], []) "f = <closure>
a = 15
", Para [Str "Without a final expression the value is the record of the bindings, as with", SoftBreak, Str "an indented block. Unlike a record in parentheses, the bindings see each", SoftBreak, Str "other:"], CodeBlock ("", ["milang"], []) "v = {sum = 3 + 4; twice = sum * 2}
", CodeBlock ("", [""], []) "v = (sum = 7; twice = 14)
", Para [Str "A scope is a value, so it can go anywhere an expression can, including as an", SoftBreak, Str "argument: ", Code ("", [], []) "max 0 {d = 5; d - 7}", Str "."], Header 2 ("bare-expressions-effect-statements", ["unnumbered", "unlisted"], []) [Str "Bare Expressions (Effect Statements)"], Para [Str "A bare expression in a scope — one not bound to a name — is evaluated for its", SoftBreak, Str "side effect. Its result is discarded and ", Strong [Str "not"], Str " included in any implicit", SoftBreak, Str "record:"], CodeBlock ("", ["milang"], []) "main world =
  world.io.println \"hello\"    -- effect, result discarded
  world.io.println \"world\"    -- effect, result discarded
  0                           -- explicit body (exit code)
", Para [Str "The first two lines run ", Code ("", [], []) "println", Str " for their side effects. The final ", Code ("", [], []) "0", Str " is the", SoftBreak, Str "return value of ", Code ("", [], []) "main", Str "."], Header 2 ("the-main-function-pattern", ["unnumbered", "unlisted"], []) [Str "The ", Code ("", [], []) "main", Str " Function Pattern"], Para [Str "A typical ", Code ("", [], []) "main", Str " combines all three concepts — local bindings, bare effect", SoftBreak, Str "expressions, and an explicit result:"], CodeBlock ("", ["milang"], []) "main world =
  name = \"milang\"                      -- local binding
  world.io.println (\"Hello, \" + name)  -- bare effect
  0                                    -- return value (exit code)
", Header 2 ("binding-order", ["unnumbered", "unlisted"], []) [Str "Binding Order"], BulletList [[Plain [Str "Bindings evaluate top-to-bottom (left-to-right in braces)."]], [Plain [Str "Later bindings may reference earlier ones; a value defined again is the", SoftBreak, Str "new one from that line on (see above)."]], [Plain [Str "The compiler tracks impure (", Code ("", [], []) "world", Str "-tainted) bindings and guarantees they", SoftBreak, Str "execute in declaration order via an auto-monad spine."]], [Plain [Str "Pure bindings can theoretically be reordered by the optimiser."]]]]