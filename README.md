# Programming Paradigms — Fall 2025

Solutions and mini-projects by **Ahmed Baha Eddine Alimi** for the Programming Paradigms course at Innopolis University. The coursework covers functional programming in Racket and Haskell and relational programming in miniKanren.

[Racket](#racket) · [Haskell](#haskell) · [miniKanren](#minikanren) · [Setup](#setup) · [Running the examples](#running-the-examples)

## Coursework

### Racket

| Assignment | What it solves | How it works |
| --- | --- | --- |
| [Problem Set 1 (PDF)](Racket/AhmedBahaEddineAlimi_problem_set_1.pdf) | Determines which lambda terms are closed and works through evaluation and Church encodings. | Tracks free and bound variables, applies call-by-value reductions step by step, and represents booleans and numbers as functions. |
| [Problem Set 2](Racket/AhmedBahaEddineAlimi_problem_set_2.rkt) | Counts elements, splits and joins lists, converts hexadecimal digits, and checks which list operations undo each other. | Processes lists recursively and uses induction and a counterexample to explain when the original list can be recovered. |
| [Problem Set 3](Racket/AhmedBahaEddineAlimi_problem_set_3.rkt) | Revisits list operations and extracts names from employee records that match an age rule. | Uses `map`, `filter`, and folds, then compares two implementations of `map` by substituting expressions step by step. |
| **[Mini-project — Property-based testing](Racket/AhmedBahaEddine_Alimi_Mini_Project_Racket.rkt)** | Looks for inputs that break a property, such as a law of `map` or the rule that `filter` cannot make a list longer. | Composes seeded pseudorandom generators and uses a lazy stream to find counterexamples. |

### Haskell

| Assignment | What it solves | How it works |
| --- | --- | --- |
| [Problem Set 6](Haskell/AhmedBahaEddineAlimi_problem_set_6.hs) | Processes strings, converts hexadecimal to decimal, decrements binary numbers, and shifts calendar dates. | Uses recursive list functions for sequence operations and applies month-length and leap-year rules to date arithmetic. |
| [Problem Set 7](Haskell/AhmedBahaEddineAlimi_problem_set_7.hs) | Infers function types, filters student records by grade, and traces lookup decisions. | Uses polymorphic types and pattern matching, with a custom `TraceFind` type that records the steps of a successful search. |
| [Problem Set 8](Haskell/AhmedBahaEddineAlimi_problem_set_8.hs) | Exercises type inference and builds an interactive text echo and reusable `IO` actions. | Keeps text transformation in a pure function and uses combinators to sequence actions, handle optional steps, and carry state. |
| [Problem Set 9](Haskell/AhmedBahaEddineAlimi_problem_set_9.hs) | Merges sorted lists, groups ascending runs, and generates palindromic numbers and pairs. | Compares list elements recursively and uses lazy lists to produce palindromes and enumerate pairs from growing prefixes. |
| **[Mini-project — Automatic differentiation](Haskell/AhmedBahaEddineAlimi_Haskell_Mini_Project.hs)** | Evaluates derivatives, finds roots of equations, and searches for minima of two-variable functions. | Carries values and derivatives through arithmetic, then applies Newton’s method and gradient descent with backtracking line search. |

### miniKanren

| Assignment | What it solves | How it works |
| --- | --- | --- |
| [Problem Set 11](MiniKanren/AhmedBahaEddineAlimi_problem_set_11.rkt) | Finds groupmates and relatives, and answers arithmetic queries over unary numbers. | Combines facts through shared groups or ancestors and defines arithmetic recursively using zero and successors. |
| [Problem Set 12](MiniKanren/AhmedBahaEddineAlimi_problem_set_12.rkt) | Checks subsequences, locates or replaces sublists, and checks whether a prefix or sublist is absent. | Looks for prefix matches at successive positions and uses constraints that require elements to differ when checking for absence. |
| **[Mini-project — Expression synthesis](MiniKanren/AhmedBahaEddineAlimi_MiniKanren_Mini_Project.rkt)** | Generates expressions, checks their types, and finds typed expressions that use every variable in a given context. | Uses recursive relations to describe expression structure and typing, with separate checks for depth and free-variable sets. |

## Setup

If you need a local copy, clone the repository and enter its root directory.

```sh
git clone https://github.com/3llimi/Programming-Paradigms-F25.git
cd Programming-Paradigms-F25
```

Install the tools for the coursework you want to run.

| Coursework | Tools |
| --- | --- |
| Racket | Racket. The full distribution includes DrRacket. [Racket downloads](https://www.racket-lang.org/download/) |
| Haskell | GHC and its interactive prompt, GHCi. [Haskell installation guide](https://www.haskell.org/downloads/) |
| miniKanren | Racket and the `faster-minikanren` package. [miniKanren setup](#minikanren-setup) |

You can work through files individually. Open the Problem Set 1 PDF in a PDF viewer or directly on GitHub.

## Running the examples

### Racket in DrRacket or the terminal

In DrRacket, open an assignment, click **Run**, and enter an expression in the **Interactions** pane. From the terminal, start `racket` and enter the same file’s module with `enter!`. This makes its definitions available at the prompt. [Racket interactive module loading](https://docs.racket-lang.org/reference/interactive.html)

```racket
(enter! "Racket/AhmedBahaEddineAlimi_problem_set_2.rkt")
(count-occurrences 'l '(h e l l o w o r l d))
; 3
```

### Haskell in GHCi

Pass the file path to `ghci` to load one assignment at a time.

```sh
ghci Haskell/AhmedBahaEddineAlimi_Haskell_Mini_Project.hs
```

At the GHCi prompt, evaluate the derivative of `example_g` at `3`.

```haskell
diff example_g (3 :: Double)
-- 4.0
```

Enter `:quit` to leave GHCi. In Problem Set 8, you can enter `smileyEcho` at the prompt to try the interactive text exercise.

### miniKanren setup

Install `faster-minikanren`. It supplies the `minikanren` modules used by the source files. [Racket package catalog](https://pkgs.racket-lang.org/package/faster-minikanren)

```sh
raco pkg install --auto faster-minikanren
```

Open a file in DrRacket and run it, or enter its module from the `racket` prompt. The following query in Problem Set 12 finds the list that results from appending `'(a b)` and `'(c d)`.

```racket
(enter! "MiniKanren/AhmedBahaEddineAlimi_problem_set_12.rkt")
(run 1 (q) (appendo '(a b) '(c d) q))
; '((a b c d))
```
