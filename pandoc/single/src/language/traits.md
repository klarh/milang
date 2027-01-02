[Header 1 ("traits--effects-", [], []) [Str "Traits & Effects (", Code ("", [], []) ":~", Str ")"], Para [Str "The ", Code ("", [], []) ":~", Str " annotation domain attaches trait or effect information to a binding. It describes ", Emph [Str "what capabilities"], Str " a function uses — console IO, file reads, process execution, and so on. Traits annotations are orthogonal to type annotations (", Code ("", [], []) "::", Str ") and can coexist on the same binding."], Header 2 ("syntax", ["unnumbered", "unlisted"], []) [Str "Syntax"], CodeBlock ("", ["milang"], []) "name :~ traitsExpr
", Para [Str "The traits expression is typically a list of effect names:"], CodeBlock ("", ["milang"], []) "greet :~ [console]
greet world = world.io.println \"hello\"
", Header 2 ("effect-names", ["unnumbered", "unlisted"], []) [Str "Effect Names"], Table ("", [], []) (Caption Nothing []) [(AlignDefault, (ColWidth 0.27586206896551724)), (AlignDefault, (ColWidth 0.7241379310344828))] (TableHead ("", [], []) [Row ("", [], []) [Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Str "Effect"]], Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Str "Capabilities covered"]]]]) [(TableBody ("", [], []) (RowHeadColumns 0) [] [Row ("", [], []) [Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "console"]], Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "io.println", Str ", ", Code ("", [], []) "io.print", Str ", ", Code ("", [], []) "io.eprintln", Str ", ", Code ("", [], []) "io.eprint", Str ", ", Code ("", [], []) "io.readLine", Str ", ", Code ("", [], []) "io.readAll"]]], Row ("", [], []) [Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "fs.read"]], Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "fs.read.file", Str ", ", Code ("", [], []) "fs.read.exists", Str ", ", Code ("", [], []) "fs.read.list", Str ", ", Code ("", [], []) "fs.read.stat"]]], Row ("", [], []) [Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "fs.write"]], Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "fs.write.file", Str ", ", Code ("", [], []) "fs.write.append", Str ", ", Code ("", [], []) "fs.write.remove", Str ", ", Code ("", [], []) "fs.write.mkdir"]]], Row ("", [], []) [Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "process"]], Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "process.exec", Str ", ", Code ("", [], []) "process.run", Str ", ", Code ("", [], []) "process.exit"]]], Row ("", [], []) [Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "env"]], Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "getEnv"]]], Row ("", [], []) [Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "time"]], Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "time.now", Str ", ", Code ("", [], []) "time.monotonic", Str ", ", Code ("", [], []) "time.sleep"]]], Row ("", [], []) [Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "random"]], Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "random.bytes", Str ", ", Code ("", [], []) "random.seed"]]], Row ("", [], []) [Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "task"]], Cell ("", [], []) AlignDefault (RowSpan 0) (ColSpan 0) [Plain [Code ("", [], []) "task.spawn", Str ", ", Code ("", [], []) "task.await", Str ", ", Code ("", [], []) "task.try", Str ", ", Code ("", [], []) "task.channel", Str ", ", Code ("", [], []) "task.send", Str ", ", Code ("", [], []) "task.recv", Str ", ", Code ("", [], []) "task.recv'", Str ", ", Code ("", [], []) "task.close", Str ", ", Code ("", [], []) "task.cancel"]]]])] (TableFoot ("", [], []) []), Para [Str "Use ", Code ("", [], []) "[]", Str " (empty list) or define a name bound to ", Code ("", [], []) "[]", Str " to declare a function as pure:"], CodeBlock ("", ["milang"], []) "pure :~ []

add :~ pure
add a b = a + b
", Header 2 ("defining-effect-groups", ["unnumbered", "unlisted"], []) [Str "Defining Effect Groups"], Para [Str "You can define reusable groups of effects:"], CodeBlock ("", ["milang"], []) "readonly :~ [console, fs.read]
readwrite :~ [console, fs.read, fs.write]
", Para [Str "Then reference those groups in other annotations."], Header 2 ("example", ["unnumbered", "unlisted"], []) [Str "Example"], CodeBlock ("", ["milang"], []) "distance :~ []
distance x1 y1 x2 y2 = (x2 - x1)**2 + (y2 - y1)**2

main world =
  world.io.println (distance 0 0 3 4)
", CodeBlock ("", [""], []) "25
", Header 2 ("combining-with-other-domains", ["unnumbered", "unlisted"], []) [Str "Combining with Other Domains"], Para [Str "All annotation domains can coexist on a single binding:"], CodeBlock ("", ["milang"], []) "add :? \"Add two numbers\"
add :: Num : Num : Num
add :~ []
add a b = a + b
", Header 2 ("how-it-is-checked", ["unnumbered", "unlisted"], []) [Str "How It Is Checked"], Para [Str "Trait annotations are ", Strong [Str "enforced"], Str " by the compiler. A capability is a value:", SoftBreak, Code ("", [], []) "world", Str ", or a part of it such as ", Code ("", [], []) "world.fs.write", Str ", passed as an argument", SoftBreak, Str "like any other. The compiler follows capabilities from ", Code ("", [], []) "main", Str " wherever they", SoftBreak, Str "go, whatever they are called: into a function's parameters, local names,", SoftBreak, Str "records, lists and closures. Calling one (", Code ("", [], []) "world.io.println", Str ", or", SoftBreak, Code ("", [], []) "fsw.remove", Str " where ", Code ("", [], []) "fsw", Str " was given ", Code ("", [], []) "world.fs.write", Str ") is its effect."], Para [Strong [Str "A function without a ", Code ("", [], []) ":~", Str " annotation has its effects inferred"], Str ", as its", SoftBreak, Str "type is: it is not checked, and its callers take on what it does. An", SoftBreak, Str "annotation is a promise the compiler holds the function to: if it does more,", SoftBreak, Str "with what it is given or what it calls, it is a compile error. ", Code ("", [], []) "main", Str " holds", SoftBreak, Str "every capability (unless it is annotated too, which limits the whole", SoftBreak, Str "program)."], CodeBlock ("", ["milang"], []) "-- Inferred: uses the console, and its callers do too
helper world = world.io.println \"ok\"

-- Given only the console, so it can only use the console
say :~ [console]
say io s = io.println s

main world =
  helper world
  say world.io \"hi\"
", CodeBlock ("", [""], []) "ok
hi
", Para [Str "Each of these is refused, though none of them names ", Code ("", [], []) "world", Str "'s effect where", SoftBreak, Str "it is declared:"], CodeBlock ("", ["milang"], []) "quiet :~ []
quiet world = world.io.println \"oops\"
-- error: quiet declared :~ [] but uses [console]

-- world under another name
tidy :~ [fs.read]
tidy w path = w.fs.write.remove path
-- error: tidy declared :~ [fs.read] but uses [fs.write]

-- only part of world, but the part that writes
killer :~ [fs.read]
killer fsw path = fsw.remove path
-- error: killer declared :~ [fs.read] but uses [fs.write]

main world =
  tidy world \"/nowhere/x\"
  killer world.fs.write \"/nowhere/y\"
", CodeBlock ("", [""], []) "error: example.mi:2:1: quiet: effect violation: quiet declared :~ [] but uses [console]
error: example.mi:16:3: tidy: effect violation: tidy declared :~ [fs.read] but uses [fs.write]
error: example.mi:17:3: killer: effect violation: killer declared :~ [fs.read] but uses [fs.write]
3 error(s)
", Para [Str "What a function does depends on what it is given, so it is checked at each", SoftBreak, Str "call with what that call gives it, and where it is defined with ", Code ("", [], []) "world", Str " for a", SoftBreak, Str "parameter named ", Code ("", [], []) "world", Str ". Where a capability goes somewhere the compiler", SoftBreak, Str "cannot follow (a C function, or a builtin such as ", Code ("", [], []) "task.spawn", Str " given a", SoftBreak, Str "function), it counts as everything it could do: the check may refuse a", SoftBreak, Str "program that would not have used a capability, never accept one that does."]]