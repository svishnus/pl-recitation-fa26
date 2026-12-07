# Programming Languages — Recitations (Fall 2026)

Most handouts are a single `.rkt` file you open in DrRacket and **Run**. Running it executes
the code, including the tests.

From recitation 3 on, most handouts are written in `#lang plai-typed`. These are plain
Racket files with comments, so you read them in the editor.

A few untyped handouts (recitations 1, 2, 3b, 7, 8, 9, and the macro handout in 5) are
[Scribble](https://docs.racket-lang.org/scribble/index.html) literate programs
(`#lang scribble/lp2`). For these, the **Scribble HTML/PDF** button also renders the
handout as a page with clickable links to the Racket docs.

Recitation 4 also has a [Lean 4](https://lean-lang.org/) file, [rec04/bexp.lean](rec04/bexp.lean). See [Setup](#setup) for how to open it.

Recitation 11 is in [Prolog](https://www.swi-prolog.org/): [rec11/recitation11.pl](rec11/recitation11.pl). See [Setup](#setup) for how to run it.

## Schedule

| #   | Topic                                                                                 | Handout                                                                                                          | Solutions                                                      |
| --- | ------------------------------------------------------------------------------------- | ---------------------------------------------------------------------------------------------------------------- | -------------------------------------------------------------- |
| 1   | Functional programming in Racket, DrRacket, recursion, lists & higher-order functions | [recitation1.rkt](rec01/recitation1.rkt)                                                                         | [recitation1-solutions.rkt](rec01/recitation1-solutions.rkt)   |
| 2   | Boolean expressions: structs, writing an interpreter, and optimizations               | [recitation2.rkt](rec02/recitation2.rkt)                                                                         | [recitation2-solutions.rkt](rec02/recitation2-solutions.rkt)   |
| 3a  | Typed boolean expressions in `plai-typed`: `define-type`, `type-case`, exhaustiveness | [recitation3a.rkt](rec03/recitation3a.rkt)                                                                       | [recitation3a-solutions.rkt](rec03/recitation3a-solutions.rkt) |
| 3b  | Pattern matching: literals, wildcards, and destructuring lists                        | [recitation3b.rkt](rec03/recitation3b.rkt)                                                                       | [recitation3b-solutions.rkt](rec03/recitation3b-solutions.rkt) |
| 4   | Adding pattern matching to the interpreter; boolean expressions and proofs in Lean    | [recitation4.rkt](rec04/recitation4.rkt), [bexp.lean](rec04/bexp.lean)                                           | [recitation4-solutions.rkt](rec04/recitation4-solutions.rkt)   |
| 5   | Environments as functions; static vs. dynamic scope                                   | [recitation5.rkt](rec05/recitation5.rkt), [macro.rkt](rec05/macro.rkt), [unhygienic.c](rec05/unhygienic.c)       | [recitation5-solutions.rkt](rec05/recitation5-solutions.rkt)   |
| 6   | Mutable state: boxes, the store, `set!`; tables as a language feature                 | [recitation6.rkt](rec06/recitation6.rkt), [arb.c](rec06/arb.c), [ltr.rkt](rec06/ltr.rkt), [rtl.ml](rec06/rtl.ml) | [recitation6-solutions.rkt](rec06/recitation6-solutions.rkt)   |
| 7   | Recursion: tying the knot with boxes; the Y and Z combinators; `rec` via Z            | [recitation7.rkt](rec07/recitation7.rkt), [recitation7-interp.rkt](rec07/recitation7-interp.rkt)                 | [recitation7-solutions.rkt](rec07/recitation7-solutions.rkt), [recitation7-interp-solutions.rkt](rec07/recitation7-interp-solutions.rkt)   |
| 8   | The lambda calculus: normal-order evaluation, Church booleans and numerals, Y         | [recitation8.rkt](rec08/recitation8.rkt)                                                                         | [recitation8-solutions.rkt](rec08/recitation8-solutions.rkt)                                                                                                                         |
| 9   | CPS and defunctionalization: continuations as functions, then as data                 | [recitation9.rkt](rec09/recitation9.rkt)                                                                         | [recitation9-solutions.rkt](rec09/recitation9-solutions.rkt)                                                                                |
| 10  | Effect handlers: handling, resuming, state, nondeterminism, combining handlers        | [recitation10.rkt](rec10/recitation10.rkt)                                                                       | [recitation10-solutions.rkt](rec10/recitation10-solutions.rkt)                                                                              |
| 11  | Nondeterminism in Prolog: backtracking, an interpreter with `flip`                    | [recitation11.pl](rec11/recitation11.pl)                                                                         | [recitation-11-solutions.pl](rec11/recitation11-solutions.pl)                                                                                |

## How these files work

- Handouts are posted **before** recitation with exercises left as `'TODO`. We fill them in
  together during the session, so bring a laptop with DrRacket if you want to code along.
- Solutions are posted **after** recitation as a separate file.

Layout convention:

```
recNN/
  recitationN.rkt            # handout (exercises as 'TODO)
  recitationN-solutions.rkt  # posted after recitation
```

Some weeks are split into parts (`recitationNa.rkt`, `recitationNb.rkt`, each with its own
solutions file).

## Setup

1. Install [Racket](https://download.racket-lang.org/) (DrRacket ships with it).
2. Open the handout in DrRacket, e.g. [rec01/recitation1.rkt](rec01/recitation1.rkt).
3. Press **Run**. You should see `"Hello, world!"` in the interactions pane — then you're set.
4. From recitation 3 on, you'll also need `plai-typed`. In DrRacket, go to
   **File → Install Package…** and enter `plai-typed`, or run `raco pkg install plai-typed`.
   To check it worked, open [rec03/recitation3a.rkt](rec03/recitation3a.rkt) and press **Run**.
   If you see test failures that say `TODO`, you're set. If you see
   `collection not found`, the package isn't installed.
5. For recitation 10, you'll also need `effect-racket`. Install it the same way: in DrRacket,
   go to **File → Install Package…** and enter `effect-racket`, or run
   `raco pkg install effect-racket`.
6. For the Lean file in recitation 4, you don't need to install anything. Open
   [live.lean-lang.org](https://live.lean-lang.org/) in your browser and paste in the contents
   of [rec04/bexp.lean](rec04/bexp.lean). The panel on the right shows the output of `#eval`
   and the proof state as you move your cursor through the file.
7. For the Prolog file in recitation 11, you don't need to install anything either. Open
   [SWISH](https://swish.swi-prolog.org/) in your browser, create a new **Program**, and paste
   in the contents of [rec11/recitation11.pl](rec11/recitation11.pl). Type queries into the
   box at the bottom right; the handout has examples to try.
