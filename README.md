# 📜 Scripting Language (Haskell)

A small scripting language with a REPL, written in Haskell: variables, arithmetic, strings, conditionals, loops, functions and file imports.

## 🎓 About

Group project for CS2006 (Haskell 2) at the University of St Andrews, worth 34% of the module. It is a team project. The group report is in [`reports/CS2006 Haskell 2 Scripting Language - Report.pdf`](<./reports/CS2006 Haskell 2 Scripting Language - Report.pdf>); the assignment text is in [`H2.md`](./H2.md).

## ✨ Features

* Variables, integers and floats (including negatives), strings, `abs`, modulo and power
* String concatenation (`++`) and `toInt` / `toString` conversion; `input` reads a line from the user
* `if ... else`, `while` loops, simple repetition, and user-defined functions (with `return`)
* `import "file"` to run other script files, and a `quit` command
* Error messages through `Either` instead of crashes
* Haskeline command history with tab completion of keywords and variable names
* QuickCheck property tests

## 🧠 How it works

* **Parsing**: `Parsing.hs` (the provided parser library) is extended in `LangParser.hs` to parse statements (import, print, while, conditional, assignment, quit, function definition and call) and numeric, string and boolean expressions.
* **Evaluation**: `Expr.hs` evaluates expressions to `Either EvalError Value`. `input` and function calls run in `REPL.hs`, because they need IO, so they cannot appear inside an ordinary expression (assign `a = input` first, then use `a`).
* **State**: a `StateT` over Haskeline's `InputT` holds a binary tree of variables, the defined functions, the word list used for tab completion, and the pending commands used to implement `import`.

## 🏗️ Run it

Install the dependencies and start the repl using `cabal run`. The repl should now be open. (Not test-built here: no Haskell toolchain was available; the command comes from the original README and `haskell2.cabal`.)

## 📖 Syntax guide

You can declare variables by
``` 
a = 1
name = "John Doe"
```

Arithmetic Expressions
```
1 + 2     - Addition
2 ^ 2     - Power
19 % 2    - Modulo
|-3.4|    - Absolute
print (1 * 2 + 10)
```

String operations
```
"This is " ++ "cool"
print("a" ++ "wesom" ++ "e")
```

Conditional Statements
```
num = 19
if(19%2 == 0) { print("Even") } else { print("Odd") }
```

Run loops using boolean expression
``` 
i = 1
while (i <= 10) { print(i) i=i+1 }
```

Functions
```
fun sayHi() { print("hi!") }
fun sayHiTo(name) { print("hi " ++ name) }
fun double(x) { return x * 2 }
``` 

import (other) files
```
import "cool.cls"
```

## 🧪 Testing
For verbose output of quickcheck tests, run `cabal repl quickcheck-tests`, then load the quickcheck module with `:l QuickCheckTests`.
Following this, you may run all the tests with `main` or `runTests`.
Run each test individually with `quickCheck prop_*`.
A full list of all property tests can be found by typing `prop_` and using the tab autocomplete feature.

## 🗂️ Example programs

`test-programs/` has sample scripts. `cool.cls` imports `mul.cls`, `cmp.cls` and `square.cls` (a menu that multiplies two numbers, compares two strings or draws a square). Import paths are relative to the repository root, so start the REPL from there and run:

```
import "test-programs/cool.cls"
```

`test.txt` and `test2.txt` are early import tests. `test2.txt` contains a `while` loop that never increments its counter, so do not run it expecting it to finish.
