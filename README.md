# EC 8206 Functional Programming — Type-Safe Expression Interpreter

Department of Electrical and Information Engineering, University of Ruhuna.
Project assignment, 20% continuous assessment.

A small arithmetic expression interpreter in Haskell, built around an algebraic
data type and pattern matching, together with an imperative counterpart in
Python used for the written comparison.

## Files

| Path | Contents |
|---|---|
| `Expr.hs` | The graded source: the `Expr`/`BExpr` algebraic data types, `eval`, `simplify`, and the list-based higher-order functions. |
| `Main.hs` | Demonstration and self-check. Prints the sample evaluations as an expected-vs-actual table and exits non-zero if any check fails. |
| `imperative/eval_imperative.py` | The same evaluator written imperatively, for Part D. Includes two runnable demonstrations of bugs the Haskell version cannot have. |
| `report/report.md` | The written report: Parts D and E, how-to-run, and the sample evaluations. Editable source. |
| `report/report.html` | The same report, styled for A4 — open in a browser and use Print → Save as PDF. |
| `report/report.pdf` | The submission copy: 4 pages, with Part D and Part E each occupying exactly one. |
| `report/build_report.py` | Regenerates `report.html` from `report.md`. A helper, not part of the graded submission. |

## How to run

Everything used is in `base`, so no package manager, `.cabal` file or network
access is needed — only a GHC installation.

```sh
# Compile with warnings on, then run the demonstration and self-check
ghc -Wall -Wincomplete-patterns -o demo Main.hs && ./demo

# Or run it directly without producing a binary
runghc Main.hs

# The imperative counterpart used in Part D of the report
python3 imperative/eval_imperative.py
```

`./demo` prints one table per section and a count of checks passed at the end.
Its exit status is `0` only if every check passed, so it can be used as a test
command.

`-Wincomplete-patterns` is not decoration: the report claims that a forgotten
constructor is a compile-time error rather than a run-time surprise, and this
flag is what makes that claim checkable. The build is warning-free.

### Editing the report

`report.md` is the single source of truth. After editing it:

```sh
python3 report/build_report.py     # regenerates report/report.html
```

Then open `report/report.html` and use Print → Save as PDF, keeping A4 and
"Default" margins (the page geometry comes from the stylesheet, so the browser
should add none of its own) and switching **off** headers and footers.

### Toolchain notes for this machine

GHC 9.10.3 was installed per-user with `ghcup`, so it is not on the default
`PATH`, and `libgmp-dev` is absent, so the linker cannot find `-lgmp`. Both are
handled by exporting two variables before building:

```sh
export PATH="$HOME/.ghcup/bin:$PATH"
export LIBRARY_PATH="$HOME/.local/lib/gmp-link:$LIBRARY_PATH"
```

`~/.local/lib/gmp-link/libgmp.so` is a symlink to the installed
`libgmp.so.10`. On a machine where GHC came from a distribution package, neither
line is needed. Add them to `~/.bashrc` to avoid repeating them.

### Trying it in GHCi

```sh
ghci Expr.hs
```

```haskell
ghci> let env = [("x", 3), ("y", 4)]
ghci> eval env (Add (Var "x") (Mul (Lit 2) (Var "y")))
Right 11.0
ghci> eval env (Div (Lit 1) (Sub (Var "x") (Lit 3)))
Left "division by zero: 1 / (x - 3)"
ghci> eval env (Var "z")
Left "undefined variable: z"
ghci> render (simplify (Add (Mul (Var "x") (Lit 1)) (Lit 0)))
"x"
ghci> evalStats env [Lit 1, Var "z", Div (Lit 1) (Lit 0)]
(1,2)
```

## Where each part of the brief is answered

| Brief | Where |
|---|---|
| Part A — `Expr` with literals, variables, four operators, plus an extension | `Expr.hs`, the `Expr` declaration. Two extensions are included: `Let` and `If` over a separate `BExpr` boolean sub-language. |
| Part A — an `Env` type | `Expr.hs`, `type Env = [(String, Double)]`. |
| Part B — `eval` by recursion and pattern matching over every constructor | `Expr.hs`, `eval` and `evalB`. One equation per constructor, no catch-all. |
| Part B — two failure cases reported through `Left` | `divByZeroError` and `undefinedVarError`; exercised by the error-handling table in `./demo`. |
| Part C — `simplify` rewriting at least three identities | `Expr.hs`, `simplify` and `rule`. Ten identities plus constant folding. |
| Part C — a function over a list using `map`, `filter` or `foldr` | `evalAll` (`map`), `failingExprs` (`filter`), `evalStats` (`foldr`), `evalBatch`/`evalErrors` (`rights`/`lefts`). |
| Part C — currying / partial application | `evalAll env = map (eval env)`; the same partial application underlies all five list functions. |
| Part D — imperative rewrite and comparison | `imperative/eval_imperative.py` and §4 of the report. |
| Part E — reflection on purity, immutability and the shape of `Expr` | §5 of the report. |

## A note on `simplify`

The rewrite `x * 0 = 0` is guarded by a `cannotFail` check, so it does **not**
fire when the other operand could fail. Without that guard, `simplify` would
turn `(1 / 0) * 0` from an error into `0`, which is valid arithmetic but changes
what the program means. The `simplify` table in `./demo` includes a column
confirming that every rewrite leaves the result of `eval` unchanged.
