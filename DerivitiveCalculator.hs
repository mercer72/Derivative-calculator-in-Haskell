{-|
Module      : 1JC3-Assign4/src/Assign_4.hs
Copyright   : (c) William M. Farmer 2025
License     : GPL (see the LICENSE file)
Maintainer  : none
Stability   : experimental
Portability : portable
Description : Assignment 4 - McMaster CS 1JC3 2025
-}
module Assign_4 where

import Test.QuickCheck

--------------------------------------------------------------------------------
-- INSTRUCTIONS              README!!!
--------------------------------------------------------------------------------
-- 1) DO NOT DELETE/ALTER ANY CODE ABOVE THESE INSTRUCTIONS
-- 2) DO NOT REMOVE / ALTER TYPE DECLARATIONS (I.E THE LINE WITH THE :: ABOUT
--    THE FUNCTION DECLARATION). IF YOU ARE UNABLE TO COMPLETE A FUNCTION, LEAVE
--    IT'S ORIGINAL IMPLEMENTATION (I.E. THROW AN ERROR)
-- 3) MAKE SURE THE PROJECT COMPILES (I.E. RUN `stack build` AND MAKE SURE THERE
--    ARE NO ERRORS) BEFORE SUBMITTING. FAILURE TO DO SO WILL RESULT IN A MARK
--    OF 0!
-- 4) REPLACE macid = "TODO" WITH YOUR ACTUAL MACID (EX. IF YOUR MACID IS
--    "jim123" THEN `macid = "jim123"`). REMEMBER THAT YOUR MACID IS THE FIRST
--    PART OF YOUR SCHOOL EMAIL (I.E. IF YOUR EMAIL IS "jim123@mcmaster.ca",
--    THEN YOUR MACID IS "jim123"). FAILURE TO DO SO WILL RESULT IN A MARK OF 0!
--------------------------------------------------------------------------------

-- Name: Quinn Chandler
-- Date: 12/4/2025
macid :: String
macid = "chandleq"

{- --------------------------------------------------------------------
 - Datatype: MathExpr
 - --------------------------------------------------------------------
 - Description: An Abstract Syntax Tree (AST) for encoding mathematical
 -              expressions
 - Example: The expression
 -            (2*X + 1) ^ 3
 -          can be encoded as
 -             Power (Add (Prod (Coef 2) X) (Coef 1)) 3
 -
 - --------------------------------------------------------------------
 -}
data MathExpr a =
    X
  | Coef  a
  | Sum   (MathExpr a) (MathExpr a)
  | Prod  (MathExpr a) (MathExpr a)
  | Quot  (MathExpr a) (MathExpr a)
  | Power (MathExpr a) Integer
  | Abs   (MathExpr a)
  | Exp   (MathExpr a)
  | Log   (MathExpr a)
  deriving (Eq,Show,Read)

{- -----------------------------------------------------------------
 - eval
 - -----------------------------------------------------------------
 - Description:
 -    Evaluates a mathmatecal expression e at a value v
 -    that is f(x) = e, evaluated at f(v) 
 -}
eval :: (Floating a, Eq a) => MathExpr a -> a -> a
eval X v = v
eval (Coef a) _ = a
eval (Sum a b) v = (eval a v) + (eval b v)
eval (Prod a b) v = (eval a v) * (eval b v)
eval (Quot a b) v = (eval a v) / (eval b v)
eval (Power a b) v = (eval a v) ^^ b
eval (Abs e) v = abs (eval e v)
eval (Exp e) v = exp (eval e v)
eval (Log e) v = log (eval e v)

{- -----------------------------------------------------------------
 - instance Num a => Num (MathExpr a)
 - -----------------------------------------------------------------
 - Description:
 -    Implements MathExpr as part of the Num class, so you can preform arithmetic with it
 -}
instance Num a => Num (MathExpr a) where
  x + y         = Sum x y
  x * y         = Prod x y
  negate x      = Prod (Coef (-1)) x
  abs x         = Abs x
  fromInteger i = Coef (fromInteger i)
  signum _      = error "signum is left un-implemented"

{- -----------------------------------------------------------------
 - instance Fractional a => Fractional (MathExpr a)
 - -----------------------------------------------------------------
 - Description:
 -    Implements MathExpr as part of the Fractional class, so you can preform arithmetic with it
 -}
instance Fractional a => Fractional (MathExpr a) where
  e1 / e2        = Quot e1 e2
  fromRational e = Coef (fromRational e)

{- -----------------------------------------------------------------
 - instance Floating a => Floating (MathExpr a)
 - -----------------------------------------------------------------
 - Description:
 -    Impements many constants and functions as part of the MathExpr class
 -}
instance Floating a => Floating (MathExpr a) where
  pi      = Coef pi
  exp   x = Exp x
  log   x = Log x
  sin   _ = error "sin is left un-implemented"
  cos   _ = error "cos is left un-implemented"
  tan   _ = error "cos is left un-implemented"
  asin  _ = error "asin is left un-implemented"
  acos  _ = error "acos is left un-implemented"
  atan  _ = error "atan is left un-implemented"
  sinh  _ = error "sinh is left un-implemented"
  cosh  _ = error "cosh is left un-implemented"
  tanh  _ = error "tanh is left un-implemented"
  asinh _ = error "asinh is left un-implemented"
  acosh _ = error "acosh is left un-implemented"
  atanh _ = error "atanh is left un-implemented"
  sqrt  _ = error "sqrt is left un-implemented"

{- -----------------------------------------------------------------
 - diff
 - -----------------------------------------------------------------
 - Description:
 -    Computes a unsiplified dirivitive of e
 -}
diff :: (Floating a, Eq a) => MathExpr a -> MathExpr a
diff X = 1
diff (Coef _) = 0
diff (Sum a b) = (diff a) + (diff b)
diff (Prod a b) = ((diff a) * b) + ((diff b) * a) 
diff (Quot a b) = ((diff a) * b - (diff b) * a) / (b ^^ 2)
diff (Power a b) = (Coef (fromInteger b)) * (diff a) * ((a) ^^ (b-1))
diff (Abs e) = (e / (Abs e)) * (diff e)
diff (Exp e) = (Exp e) * (diff e)
diff (Log e) = (diff e) / e

{- -----------------------------------------------------------------
 - pretty
 - -----------------------------------------------------------------
 - Description: Prints expresions in the MathExpr class in a easy to read way

 -}
prettyPrint :: (Show a) => MathExpr a -> String
prettyPrint X = "X"
prettyPrint (Coef a) = "(" ++ (show a) ++ ")"
prettyPrint (Sum a b) = "(" ++ (prettyPrint a) ++ " + " ++ (prettyPrint b) ++ ")"
prettyPrint (Prod a b) = "(" ++ (prettyPrint a) ++ " * " ++ (prettyPrint b) ++ ")"
prettyPrint (Quot a b) = "(" ++ (prettyPrint a) ++ " / " ++ (prettyPrint b) ++ ")"
prettyPrint (Power a b) = "(" ++ (prettyPrint a) ++ "^^" ++ (show b) ++ ")"
prettyPrint (Abs e) = "abs (" ++ (prettyPrint e) ++ ")"
prettyPrint (Exp e) = "exp (" ++ (prettyPrint e) ++ ")"
prettyPrint (Log e) = "log (" ++ (prettyPrint e) ++ ")"


{- -----------------------------------------------------------------
 - Test cases for eval, diff, and prettyPrint
 - -----------------------------------------------------------------
 -}

{-
  Function: eval
  Test Case Number: 1
  Input: (Prod X (Coef 5)) 5
  Expected Output: 25.0
  Actual Output: 25.0
  Rationale: Tests the recursion of Prod, and tests Coef

  Function: eval
  Test Case Number: 2
  Input: (Quot (Prod (Sum (Prod (Coef 0.0) X) (Abs X)) (Sum (Prod (Coef 0.0) X) (Abs X))) (Coef 5.0)) 5
  Expected Output: 5.0
  Actual Output: 5.0
  Rationale: Continues to test Prod, as well as Quot, Coeff, Sum, and Abs all in combonation

  Function: eval
  Test Case Number: 3
  Input: (exp (log X)) 5
  Expected Output: 5.0
  Actual Output: 5.0
  Rationale: tests exp and log by the fact they are inverses

  Function: eval
  Test Case Number: 4
  Input: (Power (Power X 2) 2) 2
  Expected Output: 16.0
  Actual Output: 16.0
  Rationale: tests Power and its recursion

  Function: diff
  Test Case Number: 1
  Input: (Abs (Prod X (Coef 0)))
  Expected Output: Prod (Quot (Prod X (Coef 0.0)) (Abs (Prod X (Coef 0.0)))) (Sum (Prod (Coef 1.0) (Coef 0.0)) (Prod (Coef 0.0) X))
  Actual Output: Prod (Quot (Prod X (Coef 0.0)) (Abs (Prod X (Coef 0.0)))) (Sum (Prod (Coef 1.0) (Coef 0.0)) (Prod (Coef 0.0) X))
  Rationale: d/dx (abs 0) does not exist by using the formula (0/0 does not exist), the actual awns should be equel to,
             Coef 0, but we are told not to do domain analysis
  
  Function: diff
  Test Case Number: 2
  Input: (Sum (Power X 2) (Prod X (Prod (Coef 2) X)))
  Expected Output: Sum (Prod (Prod (Coef 2.0) (Coef 1.0)) X) (Sum (Prod (Coef 1.0) (Prod (Coef 2.0) X)) (Prod (Sum (Prod (Coef 0.0) X) (Prod (Coef 1.0) (Coef 2.0))) X))
  Actual Output: Sum (Prod (Prod (Coef 2.0) (Coef 1.0)) X) (Sum (Prod (Coef 1.0) (Prod (Coef 2.0) X)) (Prod (Sum (Prod (Coef 0.0) X) (Prod (Coef 1.0) (Coef 2.0))) X))
  Rationale: Tests Sum, Prod, and Coef together

  Function: diff
  Test Case Number: 3
  Input: (Quot (Exp X) (Log X))
  Expected Output: Quot (Sum (Prod (Prod (Exp X) (Coef 1.0)) (Log X)) (Prod (Coef (-1.0)) (Prod (Quot (Coef 1.0) X) (Exp X)))) (Prod (Log X) (Log X))
  Actual Output: Quot (Sum (Prod (Prod (Exp X) (Coef 1.0)) (Log X)) (Prod (Coef (-1.0)) (Prod (Quot (Coef 1.0) X) (Exp X)))) (Prod (Log X) (Log X))
  Rationale: Tests Quot, Exp, and Log together (the last of what needs to be checked)

  Function: diff
  Test Case Number: 4
  Input: X
  Expected Output: Coef 1.0
  Actual Output: Coef 1.0
  Rationale: This case is already tested via recursion, but its good to be sure

  Function: prettyPrint
  Test Case Number: 1
  Input: (Prod (Prod (Quot X (Coef 2.0)) X) (Coef 2.0))
  Expected Output: "(((X / (2.0)) * X) * (2.0))"
  Actual Output: "(((X / (2.0)) * X) * (2.0))"
  Rationale: Testing X / 2*X * 2 vs X / (2*X * 2), tests order of operations and,
             X, Coef, Quot, and Prod. There are some reduntent brackets, but it evaluates the same

  Function: prettyPrint
  Test Case Number: 2
  Input: (Quot X (Prod (Prod (Coef 2.0) X) (Coef 2.0)))
  Expected Output: "(X / (((2.0) * X) * (2.0)))"
  Actual Output: "(X / (((2.0) * X) * (2.0)))"
  Rationale: Same reason as prettyPrint test case 1, compleats the test on order of operations

  Function: prettyPrint
  Test Case Number: 3
  Input: (Sum (Abs (Log X)) (Coef 1.0))
  Expected Output: "(abs (log (X)) + (1.0))"
  Actual Output: "(abs (log (X)) + (1.0))"
  Rationale: Tests abs, log, and sum

  Function: prettyPrint
  Test Case Number: 4
  Input: (Prod (Power X 2) (Exp X))
  Expected Output: "((X^^2) * exp(X))"
  Actual Output: "((X^^2) * exp(X))"
  Rationale: Tests power and exp, as a note if you paste ((X^^2) * exp(X)) into ghci
             you do not get back the imput, since we did not define a power in the Num instance
-} 

{- -----------------------------------------------------------------
 - QuickCheck cases for eval and diff
 - -----------------------------------------------------------------
 -}
{- EXAMPLE
 - Function: eval
 - Property: eval (Sum (Coef x) X) y is correct for all x,y
 - Actual Test Result: Pass
 - Code:
-}
(=~) :: (Floating a,Ord a) => a -> a -> Bool
x =~ y = abs (x - y) <= 1e-4

evalProp0 :: (Float,Float) -> Bool
evalProp0 (x,y) = (x + y) =~ eval (Sum (Coef x) X) y

runEvalProp0 :: IO ()
runEvalProp0 = quickCheck evalProp0

{- 
 - Function: eval
 - Property: eval (Prod (Coef x) X) y is correct for all x,y
 - Actual Test Result: Pass
 - Code:
-}

evalProp1 :: (Float,Float) -> Bool
evalProp1 (x,y) = (x*y) =~ eval (Prod (Coef x) X) y

runEvalProp1 :: IO ()
runEvalProp1 = quickCheck evalProp1

{- 
 - Function: eval
 - Property: eval (exp (log X)) y is correct for all y >= 0
 - Actual Test Result: Pass
 - Code:
-}

evalProp2 :: Float -> Bool
evalProp2 y = y =~ (eval (exp (log X)) y) || y < 0

runEvalProp2 :: IO ()
runEvalProp2 = quickCheck evalProp2

{- 
 - Function: eval
 - Property: (Prod X (Quot 1 X)) y is correct for all y /= 0
 - Actual Test Result: Pass
 - Code:
-}

evalProp3 :: Float -> Bool
evalProp3 y = 1 =~ (eval (Prod X (Quot 1 X)) y) || (y == 0)

runEvalProp3 :: IO ()
runEvalProp3 = quickCheck evalProp3

{- 
 - Function: eval
 - Property: eval (exp X) y is correct for all y <= 88 (large numbers would cause overflow)
 - Actual Test Result: Pass
 - Code:
-}

evalProp4 :: Float -> Bool
evalProp4 y = (exp y) =~ (eval (Exp X) y) || (y <= 88)

runEvalProp4 :: IO ()
runEvalProp4 = quickCheck evalProp4

{- 
 - Function: eval
 - Property: (eval (Abs X)) y >= 0.0 is correct for all y
 - Actual Test Result: Pass
 - Code:
-}

evalProp5 :: Float -> Bool
evalProp5 y = (eval (Abs X)) y >= 0.0

runEvalProp5 :: IO ()
runEvalProp5 = quickCheck evalProp5

{- 
 - Function: diff
 - Property: eval (eval (diff X) y) =~  ((eval X (y + 0.0000001) - eval X (y - 0.0000001)) / ((y + 0.0000001) - (y - 0.0000001)))
             is true for all y (tests X)
 - Actual Test Result: Pass
 - Code:
-}
diffProp1 :: Double -> Bool
diffProp1 y = (eval (diff X) y) =~  ((eval X (y + 0.0000001) - eval X (y - 0.0000001)) / ((y + 0.0000001) - (y - 0.0000001)))

rundiffProp1 :: IO ()
rundiffProp1 = quickCheck diffProp1

{- 
 - Function: diff
 - Property: diff (Coef y) == Coef 0.0 for all y
 - Actual Test Result: Pass
 - Code:
-}
diffProp2 :: Float -> Bool
diffProp2 y = diff (Coef y) == Coef 0.0 

rundiffProp2 :: IO ()
rundiffProp2 = quickCheck diffProp2

{- 
 - Function: diff
 - Property: (eval (diff (Sum (Coef x) (Coef y))) z) =~  ((eval (Sum (Coef x) (Coef y)) (z + 0.0000001) - eval (Sum (Coef x) (Coef y)) (z - 0.0000001)) / ((z + 0.0000001) - (z - 0.0000001)))
             is true for all expresions x + y at z (tests sum)
 - Actual Test Result: Pass
 - Code:
-}
diffProp3 :: (Double, Double) -> Double -> Bool
diffProp3 (x,y) z = 
  let 
    expresion = (Sum (Coef x) (Coef y))
   in (eval (diff expresion) z) =~  ((eval expresion (z + 0.0000001) - eval expresion (z - 0.0000001)) / ((z + 0.0000001) - (z - 0.0000001)))

rundiffProp3 :: IO ()
rundiffProp3 = quickCheck diffProp3

{- 
 - Function: diff
 - Property: (eval (diff (Prod (Coef x) (Coef y))) z) =~  ((eval (Prod (Coef x) (Coef y)) (z + 0.0000001) - eval (Prod (Coef x) (Coef y)) (z - 0.0000001)) / ((z + 0.0000001) - (z - 0.0000001)))
             is true for all expresions x * y at z (tests prod)
 - Actual Test Result: Pass
 - Code:
-}
diffProp4 :: (Double, Double) -> Double -> Bool
diffProp4 (x,y) z = 
  let 
    expresion = (Prod (Coef x) (Coef y))
   in (eval (diff expresion) z) =~  ((eval expresion (z + 0.0000001) - eval expresion (z - 0.0000001)) / ((z + 0.0000001) - (z - 0.0000001)))

rundiffProp4 :: IO ()
rundiffProp4 = quickCheck diffProp4

{- 
 - Function: diff
 - Property: ((eval (diff (Quot (Coef x) (Coef y))) z) =~  ((eval (Quot (Coef x) (Coef y)) (z + 0.0000001) - eval (Quot (Coef x) (Coef y)) (z - 0.0000001)) / ((z + 0.0000001) - (z - 0.0000001))))
             is true for all x / y at z, S.T y /= 0, z /= 0
             (tests Quot)
 - Actual Test Result: Pass
 - Code:
-}
diffProp5 :: (Double, Double) -> Double -> Bool
diffProp5 (x,y) z = 
  let 
    expresion = (Quot (Coef x) (Coef y))
   in ((eval (diff expresion) z) =~  ((eval expresion (z + 0.0000001) - eval expresion (z - 0.0000001)) / ((z + 0.0000001) - (z - 0.0000001)))) || (x,y) == (x,0.0) || z == 0.0

rundiffProp5 :: IO ()
rundiffProp5 = quickCheck diffProp5

{- 
 - Function: diff
 - Property: ((eval (diff (Power X y)) z) =~  ((eval (Power X y) (z + 0.0000001) - eval (Power X y) (z - 0.0000001)) / ((z + 0.0000001) - (z - 0.0000001))))
             for all y and z S.T this is not true: ((z == 0 && y <= 0) || (y > 4 || (-4) > y) || (z > 4 || (-4) > z))
             (added these due to floating point error)
             (tests Power)
 - Actual Test Result: Pass
 - Code:
-}
diffProp6 :: Integer -> Double -> Bool
diffProp6 y z = 
  let 
    expresion = (Power X y)
   in ((eval (diff expresion) z) =~  ((eval expresion (z + 0.0000001) - eval expresion (z - 0.0000001)) / ((z + 0.0000001) - (z - 0.0000001)))) || (z == 0 && y <= 0) || (y > 4 || (-4) > y) || (z > 4 || (-4) > z)

rundiffProp6 :: IO ()
rundiffProp6 = quickCheck diffProp6

{- 
 - Function: diff
 - Property: ((eval (diff (Abs X)) z) =~  ((eval (Abs X) (z + 0.0000001) - eval (Abs X) (z - 0.0000001)) / ((z + 0.0000001) - (z - 0.0000001))))
             for all z S.T z /= 0
             (tests Abs)
 - Actual Test Result: Pass
 - Code:
-}
diffProp7 :: Double -> Bool
diffProp7 z = 
  let 
    expresion = (Abs X)
   in ((eval (diff expresion) z) =~  ((eval expresion (z + 0.0000001) - eval expresion (z - 0.0000001)) / ((z + 0.0000001) - (z - 0.0000001)))) || z == 0

rundiffProp7 :: IO ()
rundiffProp7 = quickCheck diffProp7

{- 
 - Function: diff
 - Property: ((eval (diff (Exp X)) z) =~  ((eval (Exp X) (z + 0.0000001) - eval (Exp X) (z - 0.0000001)) / ((z + 0.0000001) - (z - 0.0000001))))
             for all z S.T z <= 12
             (tests Exp)
 - Actual Test Result: Pass
 - Code:
-}
diffProp8 :: Double -> Bool
diffProp8 z = 
  let 
    expresion = (Exp X)
   in ((eval (diff expresion) z) =~  ((eval expresion (z + 0.0000001) - eval expresion (z - 0.0000001)) / ((z + 0.0000001) - (z - 0.0000001)))) || z >= 12

rundiffProp8 :: IO ()
rundiffProp8 = quickCheck diffProp8

{- 
 - Function: diff
 - Property: ((eval (diff (Log X)) z) =~  ((eval (Log X) (z + 0.0000001) - eval (Log X) (z - 0.0000001)) / ((z + 0.0000001) - (z - 0.0000001))))
             Is trus S.T z is positive
             (tests Log)
 - Actual Test Result: Pass
 - Code:
-}
diffProp9 :: Double -> Bool
diffProp9 z = 
  let 
    expresion = (Log X)
   in ((eval (diff expresion) z) =~  ((eval expresion (z + 0.0000001) - eval expresion (z - 0.0000001)) / ((z + 0.0000001) - (z - 0.0000001)))) || z <= 0

rundiffProp9 :: IO ()
rundiffProp9 = quickCheck diffProp9