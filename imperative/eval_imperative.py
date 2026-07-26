"""Imperative counterpart of the Haskell interpreter in ../Expr.hs.

EC 8206 Functional Programming - Project Assignment, Part D.

This is the same evaluator written the way an imperative programmer would write
it: untyped tree nodes, a mutable dictionary for the environment, a tag-based
if/elif switch, and errors carried by exceptions. It exists so that the
comparison in the report rests on real code that can be run and compared, rather
than on assertions about code that was never written.

Two of the sections at the bottom are deliberately broken, and demonstrate two
bug classes that the Haskell version cannot express:

  * eval_missing_case - a forgotten constructor, which Python discovers at run
    time in the wrong place, and which GHC reports at compile time via
    -Wincomplete-patterns.
  * eval_leaky - a forgotten piece of save/restore bookkeeping around a mutable
    environment, which corrupts a binding in an enclosing scope. The Haskell
    version has no bookkeeping to forget, because it never assigns to anything.

Run with:  python3 eval_imperative.py
"""


class EvalError(Exception):
    """An arithmetic or name-resolution failure.

    Compare with the Haskell type `eval :: Env -> Expr -> Either String Double`.
    There, the possibility of failure is part of the type, and every caller is
    forced by the compiler to deal with it. Here it is invisible: nothing in
    `def eval_exc(node, env)` tells a reader, or a checker, that this call can
    fail, and nothing complains if the try/except is left out.
    """


# ---------------------------------------------------------------------------
# Representation
# ---------------------------------------------------------------------------
#
# Nodes are plain tuples whose first element is a string tag:
#
#   ("lit", 3.0)                     Lit 3
#   ("var", "x")                     Var "x"
#   ("add" | "sub" | "mul" | "div", left, right)
#   ("let", name, rhs, body)         Let name rhs body
#   ("if", cond, then_branch, else_branch)
#
# and for conditions:
#
#   ("blit", True) | ("bnot", c) | ("band", a, b) | ("bor", a, b)
#   ("blt" | "bgt" | "beq", left, right)
#
# Nothing constrains these tuples. ("add", 1.0, "x") is a perfectly good Python
# value, as is ("add", ("lit", 1.0)) with an operand missing, as is
# ("if", ("lit", 1.0), ...) using a number as a condition. The corresponding
# Haskell expressions -- Add (Lit 1) "x", Add (Lit 1), If (Lit 1) ... -- are all
# rejected by the compiler, the last one because BExpr is a separate type from
# Expr and so a number simply cannot appear where a condition belongs.


# ---------------------------------------------------------------------------
# Evaluation, version 1: errors as exceptions
# ---------------------------------------------------------------------------


def eval_exc(node, env):
    """Evaluate a node, raising EvalError on failure.

    `env` is a mutable dict, and the "let" case below assigns into it.
    """
    tag = node[0]

    if tag == "lit":
        return node[1]

    elif tag == "var":
        name = node[1]
        if name not in env:
            raise EvalError("undefined variable: " + name)
        return env[name]

    elif tag == "add":
        return eval_exc(node[1], env) + eval_exc(node[2], env)

    elif tag == "sub":
        return eval_exc(node[1], env) - eval_exc(node[2], env)

    elif tag == "mul":
        return eval_exc(node[1], env) * eval_exc(node[2], env)

    elif tag == "div":
        numerator = eval_exc(node[1], env)
        denominator = eval_exc(node[2], env)
        if denominator == 0:
            raise EvalError("division by zero: " + render(node))
        return numerator / denominator

    elif tag == "let":
        name, rhs, body = node[1], node[2], node[3]
        value = eval_exc(rhs, env)

        # The whole cost of using a mutable environment is in these six lines.
        # Because `env[name] = value` destroys whatever `name` used to mean, the
        # old value has to be stashed and put back afterwards, and the restore
        # has to happen even if the body raises -- hence the try/finally. The
        # Haskell version needs none of this: `eval ((name, value) : env) body`
        # builds a new environment and leaves the caller's alone, so there is
        # nothing to undo. See eval_leaky() for what forgetting it costs.
        had_binding = name in env
        saved = env.get(name)
        env[name] = value
        try:
            return eval_exc(body, env)
        finally:
            if had_binding:
                env[name] = saved
            else:
                del env[name]

    elif tag == "if":
        if eval_bool_exc(node[1], env):
            return eval_exc(node[2], env)
        else:
            return eval_exc(node[3], env)

    else:
        # This branch is the only thing standing between a typo in a tag and a
        # silent None. It is easy to write, and just as easy to leave out.
        raise EvalError("unknown node tag: " + repr(tag))


def eval_bool_exc(node, env):
    """Evaluate a condition node."""
    tag = node[0]

    if tag == "blit":
        return node[1]
    elif tag == "bnot":
        return not eval_bool_exc(node[1], env)
    elif tag == "band":
        return eval_bool_exc(node[1], env) and eval_bool_exc(node[2], env)
    elif tag == "bor":
        return eval_bool_exc(node[1], env) or eval_bool_exc(node[2], env)
    elif tag == "blt":
        return eval_exc(node[1], env) < eval_exc(node[2], env)
    elif tag == "bgt":
        return eval_exc(node[1], env) > eval_exc(node[2], env)
    elif tag == "beq":
        return eval_exc(node[1], env) == eval_exc(node[2], env)
    else:
        raise EvalError("unknown condition tag: " + repr(tag))


# ---------------------------------------------------------------------------
# Evaluation, version 2: errors as return values
# ---------------------------------------------------------------------------


def eval_sentinel(node, env):
    """Evaluate, returning (ok, value_or_message) instead of raising.

    This is the closest imperative analogue of `Either String Double`, and
    writing it out shows exactly what Haskell's Either was doing silently: every
    recursive call has to be followed by an explicit `if not ok: return` check.
    There are four of them in this function. Delete any one and the failure
    stops propagating -- `a` goes on to be used as a number when it is really an
    error message, and the program either crashes somewhere else or, worse,
    keeps going with nonsense.

    In the Haskell version the equivalent line is `x <- eval env a`, and it
    cannot be written wrongly: there is no way to get a Double out of an
    `Either String Double` without saying what should happen in the Left case,
    so the check cannot be skipped by accident.

    Only the core operators are covered here; Part D does not require the Let
    and If extensions.
    """
    tag = node[0]

    if tag == "lit":
        return (True, node[1])

    if tag == "var":
        name = node[1]
        if name not in env:
            return (False, "undefined variable: " + name)
        return (True, env[name])

    if tag in ("add", "sub", "mul", "div"):
        ok_left, left = eval_sentinel(node[1], env)
        if not ok_left:
            return (False, left)
        ok_right, right = eval_sentinel(node[2], env)
        if not ok_right:
            return (False, right)

        if tag == "add":
            return (True, left + right)
        if tag == "sub":
            return (True, left - right)
        if tag == "mul":
            return (True, left * right)
        if right == 0:
            return (False, "division by zero: " + render(node))
        return (True, left / right)

    return (False, "unknown node tag: " + repr(tag))


# ---------------------------------------------------------------------------
# Batch evaluation
# ---------------------------------------------------------------------------


def eval_batch(nodes, env):
    """Evaluate a list of nodes, returning (kept, errors, succeeded, failed).

    In Expr.hs this is four separate one-line definitions -- evalBatch,
    evalErrors, evalStats and failingExprs -- each built by composing map,
    filter or foldr with the partially applied `eval env`. Here it is one loop
    driving four mutable accumulators, because splitting it into four loops
    would mean evaluating everything four times. The functional version has the
    same problem in principle and solves it by being lazy and cheap to compose;
    the point for the comparison is that the imperative version forces the
    bundling decision on the author, while the functional one leaves each
    question answerable on its own.
    """
    kept = []
    errors = []
    succeeded = 0
    failed = 0

    for node in nodes:
        try:
            kept.append(eval_exc(node, env))
            succeeded += 1
        except EvalError as exc:
            errors.append(str(exc))
            failed += 1

    return kept, errors, succeeded, failed


# ---------------------------------------------------------------------------
# Two bugs the Haskell version cannot have
# ---------------------------------------------------------------------------


def eval_missing_case(node, env):
    """eval_exc with the "sub" case accidentally omitted and no final else.

    Python has nothing to say about this, either when the file is written or
    when it is imported. The function just falls off the end and returns None
    for any subtraction, and the mistake surfaces later and elsewhere, as a
    TypeError inside the *parent* node about NoneType.

    Compiling Expr.hs with -Wincomplete-patterns reports the same mistake before
    the program runs, names the constructor that is missing, and gives the line
    number of the function that is missing it.
    """
    tag = node[0]

    if tag == "lit":
        return node[1]
    if tag == "var":
        return env[node[1]]
    if tag == "add":
        return eval_missing_case(node[1], env) + eval_missing_case(node[2], env)
    # The "sub" case was meant to go here.
    if tag == "mul":
        return eval_missing_case(node[1], env) * eval_missing_case(node[2], env)
    # ... and with no else, the function silently returns None.


def eval_leaky(node, env):
    """eval_exc with the save/restore around the mutable "let" left out.

    One missing line. The binding introduced by a `let` now escapes its own body
    and overwrites whatever the name meant in the enclosing scope, so a later
    reference to that name reads the wrong value -- and `env` is left corrupted
    for every subsequent evaluation as well.

    This bug has no counterpart in Expr.hs. `eval ((name, value) : env) body`
    creates a new list rather than modifying the old one, so the scope of the
    new binding is exactly the sub-tree it is passed to, and the caller's
    environment is unreachable and unchanged by construction.
    """
    tag = node[0]

    if tag == "lit":
        return node[1]
    if tag == "var":
        name = node[1]
        if name not in env:
            raise EvalError("undefined variable: " + name)
        return env[name]
    if tag == "add":
        return eval_leaky(node[1], env) + eval_leaky(node[2], env)
    if tag == "let":
        name, rhs, body = node[1], node[2], node[3]
        env[name] = eval_leaky(rhs, env)  # mutate, and never put it back
        return eval_leaky(body, env)
    raise EvalError("unknown node tag: " + repr(tag))


# ---------------------------------------------------------------------------
# Pretty-printing (mirrors render / renderB in Expr.hs so that the output of
# the two programs can be compared line by line)
# ---------------------------------------------------------------------------


def render(node, prec=0):
    """Render a node in infix notation with the minimum of parentheses."""
    tag = node[0]

    if tag == "lit":
        return show_num(node[1])
    elif tag == "var":
        return node[1]
    elif tag == "add" or tag == "sub":
        op = " + " if tag == "add" else " - "
        return paren(prec > 6, render(node[1], 6) + op + render(node[2], 7))
    elif tag == "mul" or tag == "div":
        op = " * " if tag == "mul" else " / "
        return paren(prec > 7, render(node[1], 7) + op + render(node[2], 8))
    elif tag == "let":
        inner = "let " + node[1] + " = " + render(node[2]) + " in " + render(node[3])
        return paren(prec > 0, inner)
    elif tag == "if":
        inner = (
            "if "
            + render_bool(node[1])
            + " then "
            + render(node[2])
            + " else "
            + render(node[3])
        )
        return paren(prec > 0, inner)
    else:
        raise EvalError("unknown node tag: " + repr(tag))


def render_bool(node, prec=0):
    """Render a condition node in infix notation."""
    tag = node[0]

    if tag == "blit":
        return "true" if node[1] else "false"
    elif tag == "bnot":
        return paren(prec > 8, "not " + render_bool(node[1], 9))
    elif tag == "band":
        return paren(prec > 3, render_bool(node[1], 4) + " && " + render_bool(node[2], 3))
    elif tag == "bor":
        return paren(prec > 2, render_bool(node[1], 3) + " || " + render_bool(node[2], 2))
    elif tag in ("blt", "bgt", "beq"):
        op = {"blt": " < ", "bgt": " > ", "beq": " == "}[tag]
        return paren(prec > 4, render(node[1], 5) + op + render(node[2], 5))
    else:
        raise EvalError("unknown condition tag: " + repr(tag))


def paren(needed, text):
    return "(" + text + ")" if needed else text


def show_num(value):
    """Format a number the way showNum does in Expr.hs."""
    number = float(value)
    if number != number or number in (float("inf"), float("-inf")):
        return repr(number)
    if number.is_integer():
        return str(int(number))
    return repr(number)


# ---------------------------------------------------------------------------
# Demonstration
# ---------------------------------------------------------------------------

BASE_ENV = {"x": 3.0, "y": 4.0, "rate": 1.5}

# The same expressions used by the Haskell demo, so the two outputs line up.
SHARED_CASES = [
    ("add", ("lit", 3.0), ("mul", ("lit", 4.0), ("lit", 2.0))),
    ("sub", ("mul", ("var", "x"), ("var", "y")), ("lit", 2.0)),
    ("div", ("lit", 10.0), ("lit", 4.0)),
    ("div", ("lit", 10.0), ("lit", 0.0)),
    ("div", ("lit", 10.0), ("sub", ("var", "x"), ("lit", 3.0))),
    ("var", "z"),
    ("add", ("lit", 1.0), ("mul", ("lit", 2.0), ("var", "z"))),
    ("let", "n", ("lit", 5.0), ("mul", ("var", "n"), ("var", "n"))),
    ("if", ("bgt", ("var", "y"), ("var", "x")), ("lit", 1.0), ("lit", 0.0)),
]

BATCH_CASES = [
    ("add", ("lit", 1.0), ("lit", 2.0)),
    ("div", ("lit", 1.0), ("lit", 0.0)),
    ("var", "x"),
    ("var", "z"),
    ("mul", ("var", "y"), ("lit", 2.0)),
]


def heading(text):
    print()
    print(text)
    print("=" * len(text))


def result_text(node, env):
    """Run eval_exc and describe the outcome as a single string."""
    try:
        return show_num(eval_exc(node, env))
    except EvalError as exc:
        return str(exc)


def main():
    print("EC 8206 Functional Programming - imperative counterpart (Part D)")
    print("Compare this output with ./demo, the Haskell version.")

    heading("Same expressions, evaluated with exceptions for errors")
    print("%-40s  %s" % ("expression", "result"))
    print("-" * 74)
    for node in SHARED_CASES:
        print("%-40s  %s" % (render(node), result_text(node, BASE_ENV)))

    heading("Errors as return values instead of exceptions")
    for node in SHARED_CASES[:6]:
        ok, value = eval_sentinel(node, BASE_ENV)
        shown = show_num(value) if ok else value
        print("%-40s  ok=%-5s  %s" % (render(node), ok, shown))

    heading("Batch evaluation with one loop and four mutable accumulators")
    kept, errors, succeeded, failed = eval_batch(BATCH_CASES, BASE_ENV)
    print("  kept      : [" + ", ".join(show_num(v) for v in kept) + "]")
    print("  succeeded : %d" % succeeded)
    print("  failed    : %d" % failed)
    print("  errors    : " + "; ".join(errors))

    heading("Bug 1: a forgotten case, which GHC would refuse to compile")
    broken = ("add", ("lit", 1.0), ("sub", ("lit", 3.0), ("lit", 1.0)))
    print("  evaluating " + render(broken) + " with the 'sub' case omitted:")
    print("  eval_missing_case(('sub', ...)) returns %r" % (eval_missing_case(("sub", ("lit", 3.0), ("lit", 1.0)), BASE_ENV),))
    try:
        eval_missing_case(broken, BASE_ENV)
    except TypeError as exc:
        print("  the error appears in the *parent* node: TypeError: %s" % exc)

    heading("Bug 2: a leaked mutable binding, which Haskell cannot express")
    # (let x = 10 in x) + x  --  the second x is the outer x = 3, so 10 + 3 = 13.
    leak_test = (
        "add",
        ("let", "x", ("lit", 10.0), ("var", "x")),
        ("var", "x"),
    )
    print("  expression: " + render(leak_test) + "     (outer x = 3)")

    correct_env = dict(BASE_ENV)
    print(
        "  eval_exc   (restores the binding) : %s   env x is now %s"
        % (show_num(eval_exc(leak_test, correct_env)), show_num(correct_env["x"]))
    )

    leaky_env = dict(BASE_ENV)
    print(
        "  eval_leaky (forgets to restore)   : %s   env x is now %s"
        % (show_num(eval_leaky(leak_test, leaky_env)), show_num(leaky_env["x"]))
    )
    print("  Expr.hs gives 13, and has no restore step to forget.")
    print()


if __name__ == "__main__":
    main()
