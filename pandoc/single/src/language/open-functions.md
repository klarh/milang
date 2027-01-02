[Header 1 ("open-function-chaining", [], []) [Str "Open Function Chaining"], Para [Str "Milang supports ", Strong [Str "open function chaining"], Str " — when you redefine a function", SoftBreak, Str "that uses pattern matching (the ", Code ("", [], []) "->", Str " arrow), your new alternatives are", SoftBreak, Str "automatically prepended to the existing definition. The previous definition", SoftBreak, Str "becomes the fallback for values that don't match your new patterns."], Para [Str "This is milang's answer to typeclasses: no new syntax, no special declarations.", SoftBreak, Code ("", [], []) "Just", Str " define the same function again with new patterns."], Header 2 ("how-it-works", ["unnumbered", "unlisted"], []) [Str "How It Works"], Para [Str "When a binding is redefined in the same scope and the new definition uses", SoftBreak, Str "pattern matching (", Code ("", [], []) "->", Str ") ", Strong [Str "without a catch-all wildcard"], Str " (", Code ("", [], []) "_", Str "), the compiler", SoftBreak, Str "chains the two definitions together. The new alternatives are tried first;", SoftBreak, Str "if none match, the old definition handles the value."], Para [Str "If the new definition ", Strong [Str "includes"], Str " a catch-all wildcard, it fully replaces", SoftBreak, Str "the old definition — the catch-all means \"I handle everything.\""], Para [Str "Only functions chain. A plain value that happens to reuse a name", SoftBreak, Str "(", Code ("", [], []) "v = x -> 1 = \"one\"", Str " inside a block, with an outer ", Code ("", [], []) "v", Str ") is simply a new", SoftBreak, Str "value that shadows the old one."], CodeBlock ("", ["milang"], []) "-- Base: has catch-all
describe val = val -> _ = \"unknown\"

-- Extension: no catch-all — chains with base
describe val = val -> Circle = \"a circle\"; Rect = \"a rectangle\"
", Para [Str "Now ", Code ("", [], []) "describe (Circle 5)", Str " returns ", Code ("", [], []) "\"a circle\"", Str " and ", Code ("", [], []) "describe 42", Str " falls", SoftBreak, Str "through to the base, returning ", Code ("", [], []) "\"unknown\"", Str "."], Header 2 ("extensible-builtins", ["unnumbered", "unlisted"], []) [Str "Extensible Builtins"], Para [Str "Three core prelude functions are designed to be extended this way:"], Header 3 ("truthy", ["unnumbered", "unlisted"], []) [Code ("", [], []) "truthy"], Para [Code ("", [], []) "truthy", Str " is the universal boolean coercion point. It is called internally", SoftBreak, Str "by ", Code ("", [], []) "if", Str ", guards, ", Code ("", [], []) "not", Str ", ", Code ("", [], []) "&&", Str ", and ", Code ("", [], []) "||", Str ". The prelude default treats ", Code ("", [], []) "0", Str ",", SoftBreak, Code ("", [], []) "0.0", Str ", ", Code ("", [], []) "\"\"", Str ", ", Code ("", [], []) "False", Str ", ", Code ("", [], []) "Nil", Str ", and ", Code ("", [], []) "Nothing", Str " as falsy (returns ", Code ("", [], []) "0", Str ");", SoftBreak, Str "everything else is ", Code ("", [], []) "truthy", Str " (returns ", Code ("", [], []) "1", Str ")."], Para [Str "Extend ", Code ("", [], []) "truthy", Str " to teach the language how your types behave in boolean", SoftBreak, Str "contexts:"], CodeBlock ("", ["milang"], []) "Result = {Err msg; Ok val}
truthy val = val -> Err = 0; Ok = 1

main world =
  world.io.println (toString (if (Ok 42) \"yes\" \"no\"))
  world.io.println (toString (if (Err \"oops\") \"yes\" \"no\"))
  world.io.println (toString (not (Err \"fail\")))
", CodeBlock ("", [""], []) "yes
yes
0
", Header 3 ("tostring", ["unnumbered", "unlisted"], []) [Code ("", [], []) "toString"], Para [Code ("", [], []) "toString", Str " converts values to their string representation. The prelude", SoftBreak, Str "handles ", Code ("", [], []) "True", Str ", ", Code ("", [], []) "False", Str ", ", Code ("", [], []) "Nil", Str ", ", Code ("", [], []) "Nothing", Str ", and ", Code ("", [], []) "Just", Str " symbolically, then", SoftBreak, Str "falls through to ", Code ("", [], []) "_toString", Str " (the C-level primitive) for ints, floats, and", SoftBreak, Str "strings. Extend it for your own types:"], CodeBlock ("", ["milang"], []) "Pair = {Pair fst snd}
toString val = val -> Pair = \"(\" + toString val.fst + \", \" + toString val.snd + \")\"

main world =
  world.io.println (toString (Pair 1 2))
  world.io.println (toString (Pair \"hello\" True))
", CodeBlock ("", [""], []) "(1, 2)
(hello, True)
", Header 3 ("operators", ["unnumbered", "unlisted"], []) [Str "Operators"], Para [Str "The arithmetic and comparison operators, ", Code ("", [], []) "+ - * / % ** == /= < > <= >=", Str ",", SoftBreak, Str "are open functions over the primitives. An extension (a match with no", SoftBreak, Str "catch-all) handles your types, and everything else, numbers and strings", SoftBreak, Str "included, still goes to the primitive:"], CodeBlock ("", ["milang"], []) "V = {V x y}
(+) a b = a -> V = V (a.x + b.x) (a.y + b.y)
(==) a b = a -> V = a.x == b.x && a.y == b.y

main world =
  world.io.println (toString (V 1 2 + V 3 4))
  world.io.println (toString (V 1 2 == V 1 2))
  world.io.println (toString (2 + 3))
  world.io.println (toString (fold (+) (V 0 0) [V 1 1, V 2 2]))
", CodeBlock ("", [""], []) "V (x = 4; y = 6)
1
5
V (x = 3; y = 3)
", Para [Str "As with other names, an extension is in effect in its own scope: in the", SoftBreak, Str "file (and the prelude functions used there, like ", Code ("", [], []) "fold", Str " and ", Code ("", [], []) "sum", Str ") or the", SoftBreak, Str "block that defines it. Another module sees it only by importing it, as", SoftBreak, Code ("", [], []) "{(+)} = import \"vec.mi\"", Str "; a module's own definitions use it either way."], Para [Str "An extension that only matches constructors costs nothing where the", SoftBreak, Str "compiler knows the operands are numbers: those uses compile to the", SoftBreak, Str "primitive. Where it doesn't know, the program checks at run time."], Header 3 ("your-own-open-functions", ["unnumbered", "unlisted"], []) [Str "Your own open functions"], Para [Str "Any function can be open, not just the prelude's. Here ", Code ("", [], []) "eq", Str " starts as", SoftBreak, Str "structural ", Code ("", [], []) "==", Str ", and a second definition adds a case for cards (equal when", SoftBreak, Str "their ranks are), falling back to the first for everything else:"], CodeBlock ("", ["milang"], []) "Card = {Card rank suit}
eq a b = a == b
eq a b = a -> Card = a.rank == b.rank

main world =
  world.io.println (toString (eq (Card 10 \"H\") (Card 10 \"S\")))
  world.io.println (toString (eq 3 4))
", CodeBlock ("", [""], []) "1
0
", Para [Str "An extension can match a different parameter from the definition it", SoftBreak, Str "extends. Its alternatives are tried first, and the whole earlier", SoftBreak, Str "definition is the fallback. Here the second definition matches ", Code ("", [], []) "a", Str " and the", SoftBreak, Str "third matches ", Code ("", [], []) "b", Str ", so a ", Code ("", [], []) "Sym", Str " on either side is handled, and the latest", SoftBreak, Str "extension wins when both are:"], CodeBlock ("", ["milang"], []) "E = {Sym name}
add a b = a + b
add a b = a -> Sym = \"left \" + a.name
add a b = b -> Sym = \"right \" + b.name

main world =
  world.io.println (add (Sym \"x\") 1)
  world.io.println (add 1 (Sym \"y\"))
  world.io.println (toString (add 1 2))
", CodeBlock ("", [""], []) "left x
right y
3
", Header 2 ("scope-chaining", ["unnumbered", "unlisted"], []) [Str "Scope Chaining"], Para [Str "Open chaining works across scopes. A redefinition inside a function body", SoftBreak, Str "(a ", Code ("", [], []) "With", Str " block) chains with the outer scope's definition, not just", SoftBreak, Str "same-scope duplicates. Multiple levels of chaining compose naturally:"], CodeBlock ("", ["milang"], []) "Result = {Err msg; Ok val}
truthy val = val -> Err = 0; Ok = 1

main world =
  Severity = {Low; High}
  truthy val = val -> Low = 0; High = 1
  -- truthy now handles Result, Severity, AND all prelude types
  world.io.println (toString (truthy (Ok 1)))
  world.io.println (toString (truthy (Err \"x\")))
  world.io.println (toString (truthy High))
  world.io.println (toString (truthy Low))
  world.io.println (toString (truthy Nothing))
", CodeBlock ("", [""], []) "1
0
1
0
0
", Header 2 ("writing-extensible-functions", ["unnumbered", "unlisted"], []) [Str "Writing Extensible Functions"], Para [Str "To make your own functions extensible, follow this pattern:"], OrderedList (1, DefaultStyle, DefaultDelim) [[Plain [Strong [Str "Define a base"], Str " with a catch-all wildcard — this provides default behavior."]], [Plain [Strong [Str "Extend without a catch-all"], Str " — your new alternatives are prepended; the base stays as fallback."]]], CodeBlock ("", ["milang"], []) "-- Base definition (has catch-all)
describe val = val -> _ = \"something\"

-- Extension (no catch-all — chains)
Shape = {Circle radius; Rect width height}
describe val = val -> Circle = \"a circle\"; Rect = \"a rectangle\"

main world =
  world.io.println (describe (Circle 5))
  world.io.println (describe (Rect 3 4))
  world.io.println (describe 42)
", CodeBlock ("", [""], []) "a circle
a rectangle
something
", Para [Str "If you include a catch-all in an extension, it fully replaces the base —", SoftBreak, Str "use this when you genuinely want to override all behavior."], Header 2 ("replacing-a-name", ["unnumbered", "unlisted"], []) [Str "Replacing a name"], Para [Str "A definition that is not an extension (not a ", Code ("", [], []) "->", Str " match, or one with a", SoftBreak, Str "catch-all) replaces the name for the whole file or module, including the", SoftBreak, Str "helpers it is built from. Two mistakes this makes easy are reported as", SoftBreak, Str "warnings (the program still compiles):"], BulletList [[Plain [Str "A helper that meant the prelude's function calls the replacement", SoftBreak, Str "instead, passing its own arguments back unchanged, so the recursion never", SoftBreak, Str "finishes. For example, a module's ", Code ("", [], []) "map f xs = _pieces f xs", Str " whose", SoftBreak, Code ("", [], []) "_pieces f xs", Str " ends in ", Code ("", [], []) "map f xs", Str ". Give the module's function another", SoftBreak, Str "name, or the helper a different way to do the work. Recursion through", SoftBreak, Str "the name on smaller data (an iterator's ", Code ("", [], []) "map f rest", Str ") is not reported."]], [Plain [Str "A name imported with ", Code ("", [], []) "{name} = import \"...\"", Str " and then defined again in", SoftBreak, Str "the same scope: the import is never used."]], [Plain [Str "A function defined twice in the same block of a file (its top level, or", SoftBreak, Str "a block in it), the second replacing the first: the two are easy to mix", SoftBreak, Str "up. (A value defined again in a block is in scope from there on: see", SoftBreak, Link ("", [], []) [Str "Scopes"] ("/home/runner/work/milang/milang/docs-out/pandoc/single/src/language/scopes.md#scopes--bindings", ""), Str "; at the top level that is an error.) Only the", SoftBreak, Str "file's own definitions count, so a module extending or replacing a", SoftBreak, Str "function it imports, or a block shadowing an outer name, is not", SoftBreak, Str "reported; neither is an extension, which chains onto the first, nor a", SoftBreak, Str "name in a block that nothing there reads."]]]]