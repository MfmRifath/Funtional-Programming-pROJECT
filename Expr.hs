-- |
-- Module      : Expr
-- Description : A small, type-safe arithmetic expression interpreter.
--
-- EC 8206 Functional Programming — Project Assignment.
--
-- Map from the assignment brief to this file:
--
--   * Part A (language design) — 'Expr', 'BExpr', 'Env'
--   * Part B (evaluation)      — 'eval', 'evalB', 'lookupVar'
--   * Part C (higher-order)    — 'simplify', 'evalAll', 'evalBatch',
--                                'evalStats', 'evalErrors', 'failingExprs'
--
-- The names @Expr@, @Env@, @eval@, @simplify@ and @evalBatch@ keep the exact
-- signatures given in the brief's Appendix scaffold.
module Expr
  ( -- * Syntax (Part A)
    Expr (..)
  , BExpr (..)
  , Env

    -- * Evaluation (Part B)
  , eval
  , evalB
  , lookupVar
  , divByZeroError
  , undefinedVarError

    -- * Simplification (Part C)
  , simplify
  , cannotFail

    -- * Higher-order functions over lists of expressions (Part C)
  , evalAll
  , evalBatch
  , evalStats
  , evalErrors
  , failingExprs

    -- * Pretty-printing
  , render
  , renderB
  , showNum
  ) where

import Data.Either (isLeft, lefts, rights)

--------------------------------------------------------------------------------
-- Part A — Language design
--------------------------------------------------------------------------------

-- | An arithmetic expression.
--
-- This is a /sum/ type: a value of type 'Expr' is exactly one of these eight
-- shapes, and pattern matching is the only way to take one apart. The two
-- extension constructors required by Part A are 'Let' and 'If'.
data Expr
  = Lit Double            -- ^ numeric literal, e.g. @Lit 3.5@
  | Var String            -- ^ variable reference, e.g. @Var \"x\"@
  | Add Expr Expr         -- ^ addition
  | Sub Expr Expr         -- ^ subtraction
  | Mul Expr Expr         -- ^ multiplication
  | Div Expr Expr         -- ^ division (may fail; see 'eval')
  | Let String Expr Expr  -- ^ @Let x rhs body@ binds @x@ to @rhs@ inside @body@
  | If BExpr Expr Expr    -- ^ @If cond then else@; the condition is a 'BExpr'
  deriving (Show, Eq)

-- | The boolean sub-language used by 'If' conditions.
--
-- Keeping booleans in their /own/ type is the point of this declaration: a
-- 'BExpr' cannot appear where a 'Double'-valued 'Expr' is expected, and an
-- 'Expr' cannot be used as a condition. There is no truthiness coercion to get
-- wrong, and GHC rejects such a mix-up before the program ever runs.
data BExpr
  = BLit Bool          -- ^ boolean literal
  | BNot BExpr         -- ^ logical negation
  | BAnd BExpr BExpr   -- ^ conjunction
  | BOr BExpr BExpr    -- ^ disjunction
  | BLt Expr Expr      -- ^ less-than, comparing two arithmetic expressions
  | BGt Expr Expr      -- ^ greater-than
  | BEq Expr Expr      -- ^ equality
  deriving (Show, Eq)

-- | An environment: variable bindings, innermost binding first.
--
-- Because this is an ordinary immutable list, 'Let' can extend it by consing a
-- new pair on the front; the caller's environment is never modified.
type Env = [(String, Double)]

--------------------------------------------------------------------------------
-- Part B — Evaluation
--------------------------------------------------------------------------------

-- | Evaluate an expression in an environment.
--
-- Every failure is reported in the 'Left' case, so evaluation never throws and
-- never crashes. The two failure modes required by the brief are division by
-- zero and reference to an undefined variable.
--
-- There is one equation per constructor of 'Expr' and no catch-all case, so
-- GHC's @-Wincomplete-patterns@ will report it if a constructor is ever added
-- to 'Expr' and forgotten here.
eval :: Env -> Expr -> Either String Double
eval _ (Lit n) = Right n
eval env (Var x) = lookupVar x env
eval env (Add a b) = binop (+) env a b
eval env (Sub a b) = binop (-) env a b
eval env (Mul a b) = binop (*) env a b
eval env (Div a b) = do
  x <- eval env a
  y <- eval env b
  -- Guarding here is what makes division total. Left to itself, Haskell's
  -- Double division would quietly return Infinity or NaN and the mistake
  -- would surface much later, far from its cause.
  if y == 0
    then Left (divByZeroError (Div a b))
    else Right (x / y)
eval env (Let x rhs body) = do
  v <- eval env rhs
  -- (x, v) : env builds a *new* environment. Nothing is assigned to, and the
  -- env passed in by our caller is still intact after this line.
  eval ((x, v) : env) body
eval env (If cond t e) = do
  b <- evalB env cond
  -- Only the branch that is actually taken gets evaluated, so an error hiding
  -- in the other branch cannot affect the result.
  if b then eval env t else eval env e

-- | Evaluate a boolean expression in an environment.
--
-- Note that 'BAnd' and 'BOr' evaluate both operands rather than short-circuit
-- on the /error/ dimension: @BAnd (BLit False) c@ still fails if @c@ fails.
-- That is a deliberate choice — a malformed condition is reported rather than
-- masked by an accident of evaluation order.
evalB :: Env -> BExpr -> Either String Bool
evalB _ (BLit b) = Right b
evalB env (BNot c) = not <$> evalB env c
evalB env (BAnd a b) = (&&) <$> evalB env a <*> evalB env b
evalB env (BOr a b) = (||) <$> evalB env a <*> evalB env b
evalB env (BLt a b) = compareWith (<) env a b
evalB env (BGt a b) = compareWith (>) env a b
evalB env (BEq a b) = compareWith (==) env a b

-- | Look a variable up, turning a missing binding into an error message
-- instead of a @Maybe@ the caller might ignore. Built on 'lookup' from @base@.
lookupVar :: String -> Env -> Either String Double
lookupVar x env = case lookup x env of
  Just v -> Right v
  Nothing -> Left (undefinedVarError x)

-- | Shared implementation of the three total arithmetic operators.
--
-- @f \<$\> eval env a \<*\> eval env b@ reads as \"apply @f@ to both results\".
-- 'Either'\'s @Applicative@ instance does the error plumbing: if either
-- sub-evaluation is a 'Left', that error is the answer and @f@ is never called.
binop :: (Double -> Double -> Double) -> Env -> Expr -> Expr -> Either String Double
binop f env a b = f <$> eval env a <*> eval env b

-- | As 'binop', but for operators that compare two numbers and yield a 'Bool'.
compareWith :: (Double -> Double -> Bool) -> Env -> Expr -> Expr -> Either String Bool
compareWith f env a b = f <$> eval env a <*> eval env b

-- | The error message reported for a division whose divisor evaluates to zero.
divByZeroError :: Expr -> String
divByZeroError e = "division by zero: " ++ render e

-- | The error message reported for a reference to an unbound variable.
undefinedVarError :: String -> String
undefinedVarError x = "undefined variable: " ++ x

--------------------------------------------------------------------------------
-- Part C — simplify
--------------------------------------------------------------------------------

-- | Rewrite an expression using algebraic identities.
--
-- The pass is bottom-up: children are simplified first, then a rule is tried at
-- the root. That ordering means nested identities collapse in a single traversal
-- — @(x * 1) + 0@ becomes @x@, not @x + 0@.
--
-- 'simplify' is a pure function from 'Expr' to 'Expr'. It does not touch its
-- argument; it returns a new tree and leaves the original available to the
-- caller, which is what makes \"simplify, then compare against the original\"
-- a meaningful thing to do (see the self-check in @Main.hs@).
simplify :: Expr -> Expr
simplify (Lit n) = Lit n
simplify (Var x) = Var x
simplify (Add a b) = rule (Add (simplify a) (simplify b))
simplify (Sub a b) = rule (Sub (simplify a) (simplify b))
simplify (Mul a b) = rule (Mul (simplify a) (simplify b))
simplify (Div a b) = rule (Div (simplify a) (simplify b))
simplify (Let x rhs body) = Let x (simplify rhs) (simplify body)
simplify (If cond t e) = If (simplifyB cond) (simplify t) (simplify e)

-- | The rewrite rules, applied to a node whose children are already simplified.
--
-- Equations are tried top to bottom, and the final catch-all leaves anything
-- unrecognised alone, so the function is total.
rule :: Expr -> Expr
-- additive identity:  x + 0 = x,  0 + x = x
rule (Add e (Lit 0)) = e
rule (Add (Lit 0) e) = e
-- subtractive identity:  x - 0 = x
rule (Sub e (Lit 0)) = e
-- self-subtraction:  x - x = 0
rule (Sub a b) | a == b, cannotFail a = Lit 0
-- multiplicative identity:  x * 1 = x,  1 * x = x
rule (Mul e (Lit 1)) = e
rule (Mul (Lit 1) e) = e
-- annihilator:  x * 0 = 0,  0 * x = 0
rule (Mul e (Lit 0)) | cannotFail e = Lit 0
rule (Mul (Lit 0) e) | cannotFail e = Lit 0
-- division identity:  x / 1 = x
rule (Div e (Lit 1)) = e
-- constant folding
rule (Add (Lit a) (Lit b)) = Lit (a + b)
rule (Sub (Lit a) (Lit b)) = Lit (a - b)
rule (Mul (Lit a) (Lit b)) = Lit (a * b)
-- Note the guard: Div (Lit 1) (Lit 0) is deliberately *not* folded, so the
-- error is still reported at run time instead of being baked into a literal.
rule (Div (Lit a) (Lit b)) | b /= 0 = Lit (a / b)
-- nothing applies
rule e = e

-- | Simplify the arithmetic expressions embedded inside a condition, and fold
-- @not@ applied to a literal.
simplifyB :: BExpr -> BExpr
simplifyB (BLit b) = BLit b
simplifyB (BNot c) = case simplifyB c of
  BLit b -> BLit (not b)
  c' -> BNot c'
simplifyB (BAnd a b) = BAnd (simplifyB a) (simplifyB b)
simplifyB (BOr a b) = BOr (simplifyB a) (simplifyB b)
simplifyB (BLt a b) = BLt (simplify a) (simplify b)
simplifyB (BGt a b) = BGt (simplify a) (simplify b)
simplifyB (BEq a b) = BEq (simplify a) (simplify b)

-- | A conservative test for \"evaluating this cannot produce a 'Left', whatever
-- the environment\".
--
-- This guard is what keeps the @x * 0 = 0@ rewrite honest. Without it,
-- 'simplify' would turn @(1 \/ 0) * 0@ from an error into @0@ — a rewrite that
-- is valid in ordinary arithmetic but changes the meaning of the program.
-- Haskell's types cannot rule that bug out for us: @Expr -> Expr@ is satisfied
-- by any rewrite at all, sound or not. It has to be established by reasoning
-- about the code, which is precisely what this predicate does.
--
-- It is deliberately conservative. @Let \"x\" (Lit 1) (Var \"x\")@ cannot in
-- fact fail, but it is reported as unsafe because the check does not track
-- which variables are in scope. Refusing a valid rewrite costs nothing;
-- allowing an invalid one would cost correctness.
cannotFail :: Expr -> Bool
cannotFail (Lit _) = True
cannotFail (Var _) = False -- the variable might not be bound
cannotFail (Add a b) = cannotFail a && cannotFail b
cannotFail (Sub a b) = cannotFail a && cannotFail b
cannotFail (Mul a b) = cannotFail a && cannotFail b
cannotFail (Div _ _) = False -- the divisor might be zero
cannotFail (Let _ rhs body) = cannotFail rhs && cannotFail body
cannotFail (If cond t e) = cannotFailB cond && cannotFail t && cannotFail e

-- | 'cannotFail', lifted to the boolean sub-language.
cannotFailB :: BExpr -> Bool
cannotFailB (BLit _) = True
cannotFailB (BNot c) = cannotFailB c
cannotFailB (BAnd a b) = cannotFailB a && cannotFailB b
cannotFailB (BOr a b) = cannotFailB a && cannotFailB b
cannotFailB (BLt a b) = cannotFail a && cannotFail b
cannotFailB (BGt a b) = cannotFail a && cannotFail b
cannotFailB (BEq a b) = cannotFail a && cannotFail b

--------------------------------------------------------------------------------
-- Part C — higher-order functions over lists of expressions
--------------------------------------------------------------------------------

-- | Evaluate a whole list of expressions against one shared environment.
--
-- This is the required use of currying. @eval@ takes two arguments, but
-- @eval env@ supplies only the first; the result is a one-argument function
-- @Expr -> Either String Double@, which is exactly what 'map' needs. Partial
-- application like this is available for free because, in Haskell, a
-- two-argument function /is/ a one-argument function returning a function.
evalAll :: Env -> [Expr] -> [Either String Double]
evalAll env = map (eval env)

-- | Batch-evaluate a list of expressions, keeping only the successful results
-- (the signature and behaviour given in the brief's scaffold).
evalBatch :: Env -> [Expr] -> [Double]
evalBatch env = rights . evalAll env

-- | The error messages produced by the expressions that failed.
evalErrors :: Env -> [Expr] -> [String]
evalErrors env = lefts . evalAll env

-- | The expressions that fail to evaluate, found with 'filter' and the
-- partially applied @eval env@.
failingExprs :: Env -> [Expr] -> [Expr]
failingExprs env = filter (isLeft . eval env)

-- | How many expressions succeeded and how many failed, as
-- @(successes, failures)@, counted with a single right fold.
evalStats :: Env -> [Expr] -> (Int, Int)
evalStats env = foldr count (0, 0) . evalAll env
  where
    count (Right _) (s, f) = (s + 1, f)
    count (Left _) (s, f) = (s, f + 1)

--------------------------------------------------------------------------------
-- Pretty-printing
--------------------------------------------------------------------------------

-- | Render an expression in ordinary infix notation, inserting only the
-- parentheses that are actually needed.
render :: Expr -> String
render = renderPrec 0

-- | Render a boolean expression in infix notation.
renderB :: BExpr -> String
renderB = renderBPrec 0

-- | Worker for 'render'. The 'Int' is the precedence of the enclosing context:
-- a node parenthesises itself when it binds more loosely than its context.
renderPrec :: Int -> Expr -> String
renderPrec _ (Lit n) = showNum n
renderPrec _ (Var x) = x
renderPrec p (Add a b) = paren (p > 6) (renderPrec 6 a ++ " + " ++ renderPrec 7 b)
renderPrec p (Sub a b) = paren (p > 6) (renderPrec 6 a ++ " - " ++ renderPrec 7 b)
renderPrec p (Mul a b) = paren (p > 7) (renderPrec 7 a ++ " * " ++ renderPrec 8 b)
renderPrec p (Div a b) = paren (p > 7) (renderPrec 7 a ++ " / " ++ renderPrec 8 b)
renderPrec p (Let x rhs body) =
  paren (p > 0) ("let " ++ x ++ " = " ++ renderPrec 0 rhs ++ " in " ++ renderPrec 0 body)
renderPrec p (If cond t e) =
  paren (p > 0) ("if " ++ renderB cond ++ " then " ++ renderPrec 0 t ++ " else " ++ renderPrec 0 e)

-- | Worker for 'renderB'.
renderBPrec :: Int -> BExpr -> String
renderBPrec _ (BLit b) = if b then "true" else "false"
renderBPrec p (BNot c) = paren (p > 8) ("not " ++ renderBPrec 9 c)
renderBPrec p (BAnd a b) = paren (p > 3) (renderBPrec 4 a ++ " && " ++ renderBPrec 3 b)
renderBPrec p (BOr a b) = paren (p > 2) (renderBPrec 3 a ++ " || " ++ renderBPrec 2 b)
renderBPrec p (BLt a b) = paren (p > 4) (renderPrec 5 a ++ " < " ++ renderPrec 5 b)
renderBPrec p (BGt a b) = paren (p > 4) (renderPrec 5 a ++ " > " ++ renderPrec 5 b)
renderBPrec p (BEq a b) = paren (p > 4) (renderPrec 5 a ++ " == " ++ renderPrec 5 b)

-- | Wrap in parentheses when the flag is set.
paren :: Bool -> String -> String
paren True s = "(" ++ s ++ ")"
paren False s = s

-- | Show a number without a trailing @.0@ when it happens to be a whole number,
-- so that tables of results stay readable.
showNum :: Double -> String
showNum n
  | isNaN n || isInfinite n = show n
  | n == fromIntegral r = show r
  | otherwise = show n
  where
    r = round n :: Integer
