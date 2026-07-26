-- |
-- Module      : Main
-- Description : Demonstration and self-check for the 'Expr' interpreter.
--
-- EC 8206 Functional Programming — Project Assignment.
--
-- Running this program prints the sample evaluations required by the brief
-- (expected vs. actual output) and checks each one, so the tables pasted into
-- the report are real program output rather than hand-written claims. The exit
-- status is non-zero if any check fails, which makes it usable as a test suite.
--
-- Build and run:
--
-- > ghc -Wall -Wincomplete-patterns -o demo Main.hs && ./demo
--
-- or, without producing a binary:
--
-- > runghc Main.hs
module Main (main) where

import Data.List (intercalate)
import Expr
import System.Exit (exitFailure, exitSuccess)
import Text.Printf (printf)

--------------------------------------------------------------------------------
-- Test data
--------------------------------------------------------------------------------

-- | The environment every sample evaluation below is run in. Note that @z@ is
-- deliberately absent, so it can be used to trigger the undefined-variable
-- error.
baseEnv :: Env
baseEnv = [("x", 3), ("y", 4), ("rate", 1.5)]

-- | One expected-vs-actual sample: an expression, and what 'eval' should give.
data Case = Case
  { caseExpr :: Expr
  , caseExpected :: Either String Double
  }

-- | Plain arithmetic and variable lookup.
arithmeticCases :: [Case]
arithmeticCases =
  [ Case (Lit 3) (Right 3)
  , Case (Add (Lit 3) (Mul (Lit 4) (Lit 2))) (Right 11)
  , Case (Var "x") (Right 3)
  , Case (Sub (Mul (Var "x") (Var "y")) (Lit 2)) (Right 10)
  , Case (Div (Lit 10) (Lit 4)) (Right 2.5)
  , Case (Mul (Var "rate") (Add (Var "x") (Var "y"))) (Right 10.5)
  ]

-- | The two extension constructors: 'Let' and 'If' over 'BExpr'.
bindingCases :: [Case]
bindingCases =
  [ Case (Let "n" (Lit 5) (Mul (Var "n") (Var "n"))) (Right 25)
    -- An inner binding shadows the outer x = 3 ...
  , Case (Let "x" (Lit 10) (Add (Var "x") (Lit 1))) (Right 11)
    -- ... but only inside its own body: the outer x is untouched, so this is
    -- 10 + 3, not 10 + 10. Extending an immutable list cannot leak.
  , Case (Add (Let "x" (Lit 10) (Var "x")) (Var "x")) (Right 13)
  , Case (If (BGt (Var "y") (Var "x")) (Lit 1) (Lit 0)) (Right 1)
  , Case (If (BAnd (BLt (Var "x") (Var "y")) (BNot (BLit False))) (Div (Lit 1) (Lit 2)) (Lit 0)) (Right 0.5)
    -- Only the branch that is taken is evaluated, so the division by zero in
    -- the else-branch never happens.
  , Case (If (BLit True) (Lit 1) (Div (Lit 1) (Lit 0))) (Right 1)
  ]

-- | The failure cases required by Part B, reported through 'Left' rather than
-- by throwing.
errorCases :: [Case]
errorCases =
  [ Case (Div (Lit 10) (Lit 0)) (Left (divByZeroError (Div (Lit 10) (Lit 0))))
    -- The divisor is only zero after evaluation: x - 3 with x = 3.
  , Case
      (Div (Lit 10) (Sub (Var "x") (Lit 3)))
      (Left (divByZeroError (Div (Lit 10) (Sub (Var "x") (Lit 3)))))
  , Case (Var "z") (Left (undefinedVarError "z"))
    -- An error raised deep inside a nested expression propagates to the top.
  , Case (Add (Lit 1) (Mul (Lit 2) (Var "z"))) (Left (undefinedVarError "z"))
    -- A failure inside an If condition fails the whole conditional.
  , Case (If (BLt (Var "z") (Lit 1)) (Lit 1) (Lit 0)) (Left (undefinedVarError "z"))
    -- A Let-bound variable can still make a later division fail.
  , Case
      (Let "d" (Lit 0) (Div (Lit 1) (Var "d")))
      (Left (divByZeroError (Div (Lit 1) (Var "d"))))
  ]

-- | One 'simplify' sample: the expression before rewriting, and the tree it
-- should be rewritten to.
data SCase = SCase
  { sBefore :: Expr
  , sAfter :: Expr
  }

simplifyCases :: [SCase]
simplifyCases =
  [ -- x + 0 = x  and  0 + x = x
    SCase (Add (Var "x") (Lit 0)) (Var "x")
  , SCase (Add (Lit 0) (Var "x")) (Var "x")
    -- x - 0 = x
  , SCase (Sub (Var "x") (Lit 0)) (Var "x")
    -- x * 1 = x  and  1 * x = x
  , SCase (Mul (Var "x") (Lit 1)) (Var "x")
  , SCase (Mul (Lit 1) (Var "x")) (Var "x")
    -- x / 1 = x
  , SCase (Div (Var "x") (Lit 1)) (Var "x")
    -- x * 0 = 0, applied where the other operand cannot fail
  , SCase (Mul (Lit 5) (Lit 0)) (Lit 0)
  , SCase (Mul (Add (Lit 1) (Lit 2)) (Lit 0)) (Lit 0)
    -- ... and deliberately NOT applied where it would turn an error into a
    -- number. Both of these are left alone by the cannotFail guard.
  , SCase (Mul (Div (Lit 1) (Lit 0)) (Lit 0)) (Mul (Div (Lit 1) (Lit 0)) (Lit 0))
  , SCase (Mul (Var "x") (Lit 0)) (Mul (Var "x") (Lit 0))
    -- x - x = 0
  , SCase (Sub (Add (Lit 1) (Lit 2)) (Add (Lit 1) (Lit 2))) (Lit 0)
    -- Nested identities collapse in one bottom-up pass: (x * 1) + 0 = x
  , SCase (Add (Mul (Var "x") (Lit 1)) (Lit 0)) (Var "x")
    -- Constant folding
  , SCase (Add (Mul (Lit 2) (Lit 3)) (Lit 4)) (Lit 10)
    -- ... but 1 / 0 is not folded, so the error survives simplification
  , SCase (Div (Lit 1) (Lit 0)) (Div (Lit 1) (Lit 0))
    -- The pass reaches inside Let bodies and If branches too
  , SCase
      (Let "n" (Add (Lit 1) (Lit 0)) (Mul (Var "n") (Lit 1)))
      (Let "n" (Lit 1) (Var "n"))
  , SCase
      (If (BNot (BLit False)) (Add (Var "x") (Lit 0)) (Mul (Var "y") (Lit 1)))
      (If (BLit True) (Var "x") (Var "y"))
  ]

-- | A mixed batch of expressions, three of which succeed in 'baseEnv'.
batchExprs :: [Expr]
batchExprs =
  [ Add (Lit 1) (Lit 2)
  , Div (Lit 1) (Lit 0)
  , Var "x"
  , Var "z"
  , Mul (Var "y") (Lit 2)
  ]

--------------------------------------------------------------------------------
-- Main
--------------------------------------------------------------------------------

main :: IO ()
main = do
  putStrLn "EC 8206 Functional Programming - Type-safe expression interpreter"
  putStrLn "Demonstration and self-check"
  printf "\nShared environment: %s\n" (showEnv baseEnv)

  ok1 <- evalSection "Part B - eval: arithmetic and variables" arithmeticCases
  ok2 <- evalSection "Part B - eval: Let bindings and If / BExpr" bindingCases
  ok3 <- evalSection "Part B - eval: error handling (no exceptions thrown)" errorCases
  ok4 <- simplifySection
  ok5 <- batchSection

  let checks = ok1 ++ ok2 ++ ok3 ++ ok4 ++ [ok5]
      passed = length (filter id checks)

  header "Summary"
  printf "%d of %d checks passed.\n" passed (length checks)
  if and checks
    then exitSuccess
    else exitFailure

--------------------------------------------------------------------------------
-- Sections
--------------------------------------------------------------------------------

-- | Run a group of expected-vs-actual samples and print them as a table.
evalSection :: String -> [Case] -> IO [Bool]
evalSection title cases = do
  header title
  evalRow "expression" "expected" "actual" "check"
  putStrLn (replicate 111 '-')
  mapM runOne cases
  where
    runOne c = do
      let actual = eval baseEnv (caseExpr c)
          ok = actual == caseExpected c
      evalRow (render (caseExpr c)) (showResult (caseExpected c)) (showResult actual) (verdict ok)
      return ok

-- | Show each rewrite, and check both that the expected tree came out and that
-- the rewrite preserved the meaning of the expression.
simplifySection :: IO [Bool]
simplifySection = do
  header "Part C - simplify: rewrite and meaning-preservation check"
  simpRow "before" "simplified" "expected" "meaning" "check"
  putStrLn (replicate 103 '-')
  mapM runOne simplifyCases
  where
    runOne s = do
      let after = simplify (sBefore s)
          shapeOk = after == sAfter s
          -- simplify returns a new tree and leaves sBefore s intact, so both
          -- can be evaluated and compared. A rewrite that changed the result
          -- would show up here as CHANGED.
          meaningOk = eval baseEnv (sBefore s) == eval baseEnv after
          ok = shapeOk && meaningOk
      simpRow
        (render (sBefore s))
        (render after)
        (render (sAfter s))
        (if meaningOk then "same" else "CHANGED")
        (verdict ok)
      return ok

-- | Demonstrate the list-based higher-order functions and the partial
-- application of @eval baseEnv@ that they are all built from.
batchSection :: IO Bool
batchSection = do
  header "Part C - higher-order functions over a list of expressions"
  putStrLn "input expressions:"
  mapM_ (\e -> putStrLn ("  " ++ render e)) batchExprs
  let results = evalAll baseEnv batchExprs
      kept = evalBatch baseEnv batchExprs
      (nOk, nBad) = evalStats baseEnv batchExprs
      errs = evalErrors baseEnv batchExprs
      bad = failingExprs baseEnv batchExprs
      ok =
        kept == [3, 3, 8]
          && (nOk, nBad) == (3, 2)
          && length errs == 2
          && length bad == 2
  putStrLn ""
  putStrLn ("  evalAll      (map)    : [" ++ intercalate ", " (map showResult results) ++ "]")
  putStrLn ("  evalBatch    (rights) : [" ++ intercalate ", " (map showNum kept) ++ "]")
  printf "  evalStats    (foldr)  : %d succeeded, %d failed\n" nOk nBad
  putStrLn ("  evalErrors   (lefts)  : " ++ intercalate "; " errs)
  putStrLn ("  failingExprs (filter) : " ++ intercalate ", " (map render bad))
  printf "\n  check: %s\n" (verdict ok)
  return ok

--------------------------------------------------------------------------------
-- Output helpers
--------------------------------------------------------------------------------

-- | A section heading, underlined to its own width.
header :: String -> IO ()
header t = do
  putStrLn ""
  putStrLn t
  putStrLn (replicate (length t) '=')

-- | One row of the eval table.
evalRow :: String -> String -> String -> String -> IO ()
evalRow a b c d = printf "%-40s  %-30s  %-30s  %s\n" (clip 40 a) (clip 30 b) (clip 30 c) d

-- | One row of the simplify table.
simpRow :: String -> String -> String -> String -> String -> IO ()
simpRow a b c d e =
  printf "%-34s  %-24s  %-24s  %-8s  %s\n" (clip 34 a) (clip 24 b) (clip 24 c) d e

-- | Render an evaluation result: the number itself, or the error message.
showResult :: Either String Double -> String
showResult (Right v) = showNum v
showResult (Left msg) = msg

-- | Render an environment as @[x = 3, y = 4]@.
showEnv :: Env -> String
showEnv env = "[" ++ intercalate ", " [x ++ " = " ++ showNum v | (x, v) <- env] ++ "]"

verdict :: Bool -> String
verdict True = "PASS"
verdict False = "FAIL"

-- | Truncate to a maximum width so a long string cannot break the table.
clip :: Int -> String -> String
clip n s
  | length s <= n = s
  | otherwise = take (n - 3) s ++ "..."
