# FuncIMP

FuncIMP is a small imperative language written in Haskell. It extends IMP-style
commands with named functions, local expression bindings, and print operations.

## Requirements

- GHC
- Cabal
- No third-party Haskell packages

## Build and run

Run these commands from the `funcIMP` project directory:

```sh
make build
cabal run funcimp -- examples/factorial.fimp 6
```

The Cabal command builds the executable if needed, so a separate build step is
optional. It should print `720` for the command above.

The first arguments after the source file are natural-number inputs for
`main`. FuncIMP uses Haskell `Integer` values, so there is no fixed machine
integer overflow for ordinary computations. Division and modulo require a
non-zero divisor.

Run the test suite:

```sh
make test
```

## Example programs

| File | Operation |
|---|---|
| `examples/add.fimp` | m + n |
| `examples/half.fimp` | floor(n / 2) |
| `examples/factorial.fimp` | n! |
| `examples/fibonacci.fimp` | Fibonacci(n) |
| `examples/local_and_print.fimp` | Local `let ... in ...` bindings and printing |

Try the examples:

```sh
cabal run funcimp -- examples/add.fimp 7 5
cabal run funcimp -- examples/half.fimp 9
cabal run funcimp -- examples/factorial.fimp 6
cabal run funcimp -- examples/fibonacci.fimp 10
cabal run funcimp -- examples/local_and_print.fimp 4
```

`print` output appears first; the value returned by `main` appears last. The
local-bindings example prints and returns the same value, so its result appears
twice.

## Syntax

```text
Program ::= Function*
Function ::= "fun" Name "(" Parameters ")" "{" Statement* "}"
Statement ::= "var" Name ":=" Expr ";"
            | Name ":=" Expr ";"
            | Name "(" Arguments ")" ";"
            | "if" Expr "then" "{" Statement* "}" ["else" "{" Statement* "}"]
            | "while" Expr "do" "{" Statement* "}"
            | "print" "(" Expr ")" ";"
            | "return" Expr ";"
            | "{" Statement* "}"
Expr ::= Integer | "true" | "false" | Name | Name "(" Arguments ")"
       | "let" Name "=" Expr "in" Expr | "-" Expr | "!" Expr
       | Expr ("+" | "-" | "*" | "/" | "%") Expr
       | Expr ("==" | "<=" | "<" | ">") Expr
       | Expr ("&&" | "||") Expr
```

Conditions treat zero as false and any non-zero integer as true. Comparisons
and logical operators return `1` for true and `0` for false. Integer division
uses floor division; for example, `9 / 2` returns `4`. Comments use `//` or
`/* ... */`.


### Author  
Abdulrazig Adam MSc Advanced Computer Science University of Birmingham
