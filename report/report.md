# A Type-Safe Arithmetic Expression Interpreter in Haskell

**EC 8206 — Functional Programming · Project Assignment (20%)**
Department of Electrical and Information Engineering, University of Ruhuna

---

## 1. What was built

An arithmetic expression interpreter in Haskell. `Expr.hs` holds the algebraic
data types, the evaluator `eval`, the rewriting pass `simplify` and five
higher-order functions over lists of expressions; `Main.hs` prints every sample
evaluation as an expected-vs-actual table and checks it, exiting non-zero on any
failure. `Expr` has eight constructors — numeric literals, variable references,
the four arithmetic operators, and two extension constructors: `Let` for local
bindings, and `If`, whose condition is drawn from a *separate* boolean type
`BExpr`. The brief asks for one extension; both are included because the second
type is what makes §5's argument about booleans and numbers concrete rather than
hypothetical.

```haskell
data Expr = Lit Double | Var String
          | Add Expr Expr | Sub Expr Expr | Mul Expr Expr | Div Expr Expr
          | Let String Expr Expr        -- Let x rhs body
          | If  BExpr Expr Expr         -- condition is a BExpr, not an Expr

data BExpr = BLit Bool | BNot BExpr | BAnd BExpr BExpr | BOr BExpr BExpr
           | BLt Expr Expr | BGt Expr Expr | BEq Expr Expr

type Env = [(String, Double)]

eval :: Env -> Expr -> Either String Double
```

A third file, `imperative/eval_imperative.py`, is the imperative counterpart
discussed in §4 — a runnable program, not an illustration.

## 2. How to run

```sh
ghc -Wall -Wincomplete-patterns -o demo Main.hs && ./demo   # compile and self-check
runghc Main.hs                                              # or run directly
python3 imperative/eval_imperative.py                       # the Part D counterpart
```

Everything used is in `base`, so no `.cabal` file, package manager or network
access is required. The build is warning-free with `-Wincomplete-patterns` on —
which matters, because §4's claim that a forgotten constructor is a compile-time
error is only checkable with that flag enabled.

## 3. Sample evaluations

Produced by `./demo`; expected values are written out in `Main.hs` and compared
against what `eval` returns. Note that failures come back as ordinary values, so
they can be tabulated in the same column as successes.

**Evaluation** (environment `[x = 3, y = 4, rate = 1.5]`; `z` is deliberately
unbound):

| Expression | Expected | Actual | Check |
|---|---|---|---|
| `3 + 4 * 2` | 11 | 11 | PASS |
| `rate * (x + y)` | 10.5 | 10.5 | PASS |
| `10 / 4` | 2.5 | 2.5 | PASS |
| `let n = 5 in n * n` | 25 | 25 | PASS |
| `(let x = 10 in x) + x` | 13 | 13 | PASS |
| `if y > x then 1 else 0` | 1 | 1 | PASS |
| `if x < y && not false then 1 / 2 else 0` | 0.5 | 0.5 | PASS |
| `if true then 1 else 1 / 0` | 1 | 1 | PASS |
| `10 / 0` | division by zero: 10 / 0 | division by zero: 10 / 0 | PASS |
| `10 / (x - 3)` | division by zero: 10 / (x - 3) | division by zero: 10 / (x - 3) | PASS |
| `z` | undefined variable: z | undefined variable: z | PASS |
| `1 + 2 * z` | undefined variable: z | undefined variable: z | PASS |
| `let d = 0 in 1 / d` | division by zero: 1 / d | division by zero: 1 / d | PASS |

Four rows do more than check arithmetic. `(let x = 10 in x) + x` gives 13, not
20, because the inner binding extends a *new* environment and cannot escape its
body. `if true then 1 else 1 / 0` succeeds because only the branch taken is
evaluated. `10 / (x - 3)` has a divisor that is zero only after evaluation. And
`1 + 2 * z` shows a failure three levels down reaching the top with no plumbing
at the intermediate nodes.

**Simplification.** The `meaning` column re-evaluates both the original and the
rewritten expression and confirms they still produce the same result — possible
only because `simplify` returns a new tree instead of modifying its argument.

| Before | Simplified | Meaning | Check |
|---|---|---|---|
| `x + 0` | `x` | same | PASS |
| `x * 1 + 0` | `x` | same | PASS |
| `2 * 3 + 4` | `10` | same | PASS |
| `5 * 0` | `0` | same | PASS |
| `1 / 0 * 0` | `1 / 0 * 0` | same | PASS |
| `1 / 0` | `1 / 0` | same | PASS |
| `let n = 1 + 0 in n * 1` | `let n = 1 in n` | same | PASS |
| `if not false then x + 0 else y * 1` | `if true then x else y` | same | PASS |

The last four rows matter most: `1 / 0 * 0` is left alone rather than rewritten
to `0` and `1 / 0` is not folded, so both still fail when evaluated (see §5),
while the final two show the pass reaching inside `Let` bodies and `If` branches
and folding a condition.

**Higher-order functions**, over the batch `[1 + 2, 1 / 0, x, z, y * 2]`:

```
evalAll      (map)    : [3, division by zero: 1 / 0, 3, undefined variable: z, 8]
evalBatch    (rights) : [3, 3, 8]
evalStats    (foldr)  : 3 succeeded, 2 failed
evalErrors   (lefts)  : division by zero: 1 / 0; undefined variable: z
failingExprs (filter) : 1 / 0, z
```

All five are built from the single partial application `eval env`, which is what
lets one two-argument function serve `map`, `filter` and `foldr` unchanged.

The complete run reports **35 of 35 checks passed** and exits with status 0.

<!-- pagebreak -->

## 4. Part D — Comparison with an imperative implementation

The core of `eval`, written imperatively; the full version, with the two
deliberately broken variants referred to below, is in
`imperative/eval_imperative.py`.

```python
def eval_exc(node, env):                       # env is a mutable dict
    tag = node[0]
    if   tag == "lit": return node[1]
    elif tag == "var":
        if node[1] not in env:
            raise EvalError("undefined variable: " + node[1])
        return env[node[1]]
    elif tag == "add": return eval_exc(node[1], env) + eval_exc(node[2], env)
    elif tag == "sub": return eval_exc(node[1], env) - eval_exc(node[2], env)   # "mul" likewise
    elif tag == "div":
        num, den = eval_exc(node[1], env), eval_exc(node[2], env)
        if den == 0: raise EvalError("division by zero")
        return num / den
    elif tag == "let":
        name, value = node[1], eval_exc(node[2], env)
        had, saved = name in env, env.get(name)         # save
        env[name] = value                               # mutate
        try:     return eval_exc(node[3], env)
        finally:                                        # restore
            if had: env[name] = saved
            else:   del env[name]
    else: raise EvalError("unknown node tag: " + repr(tag))
```

**How errors are represented and propagated.** In Haskell the possibility of
failure is part of the type: `eval :: Env -> Expr -> Either String Double`. A
caller cannot reach the `Double` without saying what to do when there isn't one,
so the check cannot be skipped by accident; inside `eval`, `Either`'s monad
instance does the propagation — in `x <- eval env a`, a `Left` abandons the rest
of the block and becomes the result. Python's
`def eval_exc(node, env)` advertises nothing, and a caller who omits the
`try/except` gets a traceback rather than a compile error. I also wrote
`eval_sentinel`, returning `(ok, value)` pairs — the direct analogue of `Either`.
It needs four explicit `if not ok: return` checks, and deleting any one lets an
error message travel onward *as a number*: exactly the failure mode `Either`
makes unwritable. Because errors are ordinary
values rather than control flow, they can also be handled as data —
`evalErrors env = lefts . map (eval env)` collects every failure in a batch in
one line, where the loop version needs a `try/except` inside it and four mutable
accumulators.

**Where mutable state appears.** In the Haskell version, nowhere. `Let` is
`eval ((x, v) : env) body`: the binding is *consed* onto a new list, and the
caller's `env` is not merely unmodified but unreachable from anything the callee
does, so the binding's scope is exactly the subtree that list is passed to. The
Python version must assign into a shared dictionary, destroying the name's
previous meaning, so correctness rests on six lines of save/restore wrapped in
`try/finally`. `eval_leaky` omits
the restore — one line — and on `(let x = 10 in x) + x` with an outer `x = 3` it
returns **20** instead of 13, leaving `env["x"]` corrupted at 10 for every later
evaluation. Haskell has no restore step to forget.

**What the type checker rules out before the program runs.** Three classes of
bug are simply unavailable. *Malformed trees*: `Add (Lit 1) "x"`, `Add (Lit 1)`
and `Lit "3"` are all rejected, whereas the tuples `("add", 1.0, "x")` and
`("add", ("lit", 1.0))` are ordinary Python values that fail only if control
reaches them. *Confusing booleans with numbers*: `BExpr` is a different
type from `Expr` with no coercion between them, so `If (Lit 1) t e` and
`Add (BLit True) e` do not compile — Python's truthiness happily runs
`("if", ("lit", 1.0), …)`. *Forgotten cases*: deleting the `Sub` equation from a
copy of `Expr.hs` and recompiling names the omission, before anything runs:

```
ExprBroken.hs:104:1: warning: [GHC-62161] [-Wincomplete-patterns]
    Pattern match(es) are non-exhaustive
    In an equation for ‘eval’:
        Patterns of type ‘Env’, ‘Expr’ not matched: _ (Sub _ _)
```

In Python the same omission is invisible: with no final `else`,
`eval_missing_case` returns `None` for every subtraction, and the mistake
surfaces in the *parent* node as
`TypeError: unsupported operand type(s) for +: 'float' and 'NoneType'` — the
wrong place, and only on runs that exercise it.

What it does *not* rule out matters too: `Div (Lit 1) (Lit 0)` is a well-typed
`Expr` — which is exactly why `eval` returns `Either String Double`.

<!-- pagebreak -->

## 5. Part E — Reflection

**Pure functions.** `eval :: Env -> Expr -> Either String Double` has no `IO` in
it, and in Haskell that is a guarantee rather than a convention: evaluating it
cannot read a file, print, consult a clock or touch a global. Three consequences
appear directly in this project. Because `eval env e` always denotes the same
value, it can be replaced by that value anywhere — which is what makes the
self-check in `Main.hs` legitimate, since it evaluates both the original and the
simplified expression and compares them, with no risk of the first evaluation
disturbing the second. Because neither operand can affect the other, evaluation
order is irrelevant, and `binop` can be written `f <$> eval env a <*> eval env b`
without deciding which side runs first. And because there is no hidden state, the
tests need no fixture or teardown: the cases in `Main.hs` are literal expressions
paired with literal expected answers. Python's `eval_exc` has the same *shape*
but is not pure — it writes into `env`, so calling it twice on the same arguments
is not guaranteed to give the same answer, as `eval_leaky` shows.

**Immutability.** Two places make it concrete. First the `Let` case:
`eval ((x, v) : env) body` *constructs* rather than assigns, so afterwards the
original `env` still describes exactly what it did before, and the new list
shares its tail with the old one — cheap as well as safe. Because `lookup`
returns the first match and the new pair sits at the front, shadowing falls out
for free; because the extended list is passed only to `body`, the binding cannot
escape its scope. The sample `(let x = 10 in x) + x` evaluating to 13 rather than
20 is that property being observed. Second, `simplify :: Expr -> Expr` returns a
new tree and leaves its argument alone, which is what allows the original and the
rewritten expression to be held at once and checked for equal meaning. A
`simplify` that edited in place would have destroyed the thing the check compares
against.

**Why the shape of `Expr` rules out invalid expressions.** `Expr` is a sum of
products: eight alternatives, each with a fixed number of fields of fixed type.
An ill-formed expression is therefore not a value that exists — no `Add` with one
operand, no `Lit` holding a string, no node with a missing child — so `eval`
needs no defensive checks against any of them. Splitting the language into two
types sharpens this: since `If`'s condition field has type `BExpr`, and `BExpr`
and `Expr` are unrelated, "used a number as a condition" and "added a boolean to
a number" are not runtime bugs to test for but sentences the language cannot
express. And because a value of type `Expr` is exactly one of eight known shapes,
exhaustiveness is checkable: `eval`, `simplify`, `cannotFail` and `render` each
have one equation per constructor and no catch-all, so a ninth constructor
produces a compile error at each of the four places needing an update instead of
four silent wrong answers.

**Where static typing stops.** Two limits deserve stating. Division by zero and
unbound variables are well-typed, so they are handled by `Either` at run time
instead. More sharply: `Expr -> Expr` is satisfied by *any* function from
expressions to expressions, sound or not. Nothing in that type stops `simplify`
rewriting `x * 0` to `0`, and on `(1 / 0) * 0` that rewrite silently turns
`Left "division by zero: 1 / 0"` into `Right 0`. I guard the rule with
`cannotFail`, which conservatively reports whether a subtree can fail whatever
the environment, and §3 confirms the rewrite is withheld in exactly that case.
But that is a proof obligation discharged by reasoning about the code, not by the
compiler — the clearest illustration here of where the type checker's guarantees
end and the programmer's responsibility
begins.

## 6. References and acknowledgements

1. Hutton, G. *Programming in Haskell*, 2nd ed. Cambridge University Press,
   2016. Chapter 8 ("Declaring types and classes") is the source of the
   `Expr`-plus-recursive-`eval` pattern this project is built on.
2. *GHC User's Guide*, §"Warnings and sanity-checking", for `-Wall` and
   `-Wincomplete-patterns`.

> **Declaration — complete before submitting.** §7 of the brief requires that
> external code and references be cited, and that AI-generated code be
> attributed. Record below, accurately and in line with departmental policy,
> what assistance was used and for what, then delete this line.
>
> - Assistance used: ______________________________________________
> - Scope (design, drafting, code generation, review): ______________
