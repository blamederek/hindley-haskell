# Hindley

A small ML-like language with full Hindley-Milner type inference, algebraic
data types, pattern matching and a REPL, written in Haskell. No parser
generators: the lexer, parser, type checker and evaluator are all in `src/`.

```ocaml
type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree

let rec insert x = function
  | Leaf -> Node (Leaf, x, Leaf)
  | Node (l, y, r) ->
      if x < y then Node (insert x l, y, r)
      else if x > y then Node (l, y, insert x r)
      else Node (l, y, r)

(* inferred: insert : 'a -> 'a tree -> 'a tree *)
```

## Quick start

Install GHC and Cabal with [GHCup](https://www.haskell.org/ghcup/), then download in order:

```
cabal update
cabal build
cabal run hindley                               # REPL
cabal run hindley -- run examples/queens.ml     # run a program
cabal run hindley -- check examples/tour.ml     # print inferred types only
cabal test
```

## What it catches before running

```
> fun x -> x x;;
Type error ...: cannot construct an infinite type

> function Some x -> x;;
Warning ...: non-exhaustive match, for example: None

> 1 + "a";;
Type error at line 1, column 3: type mismatch
  expected: int
  actual:   string
```

A whole file is type-checked before any of it runs.

## Language

| Feature | Syntax |
|---|---|
| Bindings | `let x = e`, `let f x y = e`, `let rec f = ... and g = ...` |
| Functions | `fun x y -> e`, `function p -> e \| q -> f` |
| Data | `type 'a t = A \| B of 'a * int` |
| Matching | `match e with p -> a \| q -> b` (nested patterns, literals) |
| Built-in data | `int`, `bool`, `string`, `unit`, tuples, `[1; 2]`, `x :: xs` |
| Operators | `+ - * / mod`, `= <> < > <= >=`, `&& \|\|`, `^ @ \|>`, `(+)` |
| Annotations | `(e : int list)`, `let f (x : int) : int = x` |

The standard library (`option`, `map`, `filter`, `fold_left`, `range` and more)
is written in the language itself: see `src/Stdlib.hs`.

## How it works

| File | Role |
|---|---|
| `Lexer.hs`, `Parser.hs` | Hand-written lexer and precedence-climbing parser |
| `Infer.hs` | Unification with occurs check, level-based let-generalisation |
| `Exhaustive.hs` | Maranget's usefulness algorithm: missing and unused cases |
| `Eval.hs` | Strict evaluator; closures are Haskell functions |
| `Session.hs` | Ties parsing, checking and evaluation together |

The language has no mutable references, so it needs no value restriction.

## Limitations

No modules, records, guards, or-patterns or user-defined operators. Types and
constructors cannot be redefined. Type annotation variables such as `'a` are
flexible, as in OCaml, not rigid.

A mini programming language that figures out your types and catches mistakes before you even run your code.
