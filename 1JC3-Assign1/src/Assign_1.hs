{-|
Module      : 1JC3-Assign1.Assign_1.hs
Copyright   :  (c) Curtis D'Alves 2022
License     :  GPL (see the LICENSE file)
Maintainer  :  none
Stability   :  experimental
Portability :  portable

Description:
  Assignment 1 -- McMaster CS 1JC3 2025.

  Modified by W. M. Farmer 13 September 2025.
-}
module Assign_1 where

-----------------------------------------------------------------------------------------------------------
-- INSTRUCTIONS              README!!!
-----------------------------------------------------------------------------------------------------------
-- 1) DO NOT DELETE/ALTER ANY CODE ABOVE THESE INSTRUCTIONS AND DO NOT ADD ANY IMPORTS
-- 2) DO NOT REMOVE / ALTER TYPE DECLERATIONS (I.E THE LINE WITH THE :: ABOUT THE FUNCTION DECLERATION)
--    IF YOU ARE UNABLE TO COMPLETE A FUNCTION, LEAVE IT'S ORIGINAL IMPLEMENTATION (I.E. THROW AN ERROR)
-- 3) MAKE SURE THE PROJECT COMPILES (I.E. RUN STACK BUILD AND MAKE SURE THERE ARE NO ERRORS) BEFORE
--    SUBMITTING, FAILURE TO DO SO WILL RESULT IN A MARK OF 0
-- 4) REPLACE macid = "TODO" WITH YOUR ACTUAL MACID (EX. IF YOUR MACID IS jim THEN macid = "jim")
-----------------------------------------------------------------------------------------------------------

-- Name: Yvonne Zhou
-- Date: September 27th, 2025
macid :: String
macid = "zhoux220"

(***) :: Double -> Double -> Double
x *** y = if x >= 0 then x ** y else -((-x) ** y)

(===) :: Double -> Double -> Bool
x === y =
  let tol = 1e-3
  in abs (x-y) <= tol

{- -----------------------------------------------------------------
 - cubicQ
 - -----------------------------------------------------------------
 - Description:
 -   Computes the value of Q from a, b, and c using the formula
 -   Q = (3ac - b^2) / 9a^2
 -}
cubicQ :: Rational -> Rational -> Rational -> Rational
cubicQ a b c = (3*a*c-b^2)/(9*a^2)

{- -----------------------------------------------------------------
 - cubicR
 - -----------------------------------------------------------------
 - Description:
 -   Computes the value of R from a, b, c, and d using the formula
 -   R = (9abc - 27a^2d - 2b^3) / 54a^3
 -}
cubicR :: Rational -> Rational -> Rational -> Rational -> Rational
cubicR a b c d = (9*a*b*c - 27*a^2*d - 2*b^3) /(54*a^3)

{- -----------------------------------------------------------------
 - cubicDiscSign
 - -----------------------------------------------------------------
 - Description:
 -   Computes the sign of the discriminant from Q and R using the formula
 -   disc = Q^3 + R^2
 Returns:
  -   -1 if the discriminant is negative
  -    0 if the discriminant is zero
  -    1 if the discriminant is positive
 -}
cubicDiscSign :: Rational -> Rational -> Int
cubicDiscSign q r =
  let disc = q^^3 + r^^2
  in if disc < 0 then -1
     else if disc == 0 then 0
     else 1

{- -----------------------------------------------------------------
 - cubicS
 - -----------------------------------------------------------------
 - Description:
 -   Computes the value of S from Q and R using the formula
 -   S = cubicRoot (R + sqrt (R^2 + Q^3))
 -}

cubicRoot :: Double -> Double
cubicRoot x 
 | x >= 0 = x ** (1/3) 
 | otherwise = - ((-x) ** (1/3))
 -- cubic root function: helper function

cubicS :: Rational -> Rational -> Double
cubicS q r = cubicRoot (r' + sqrt (r'^2 + q'^3))
  where
    r' = fromRational r :: Double
    q' = fromRational q :: Double

{- -----------------------------------------------------------------
 - cubicT
 - -----------------------------------------------------------------
 - Description:
 -   Computes the value of T from Q and R using the formula
 -   T = cubicRoot (R - sqrt (R^2 + Q^3))

 -}
cubicT :: Rational -> Rational -> Double
cubicT q r = cubicRoot (r' - sqrt (r'^2 + q'^3))
 where
    r' = fromRational r :: Double
    q' = fromRational q :: Double

{- -----------------------------------------------------------------
 - cubicRealSolutions
 - -----------------------------------------------------------------
 - Description:
 -   Computes a list of real solutions from a, b, c, and d using cubicDiscSign, cubicS and cubicT.
 -}
cubicRealSolutions :: Rational -> Rational -> Rational -> Rational -> [Double]
cubicRealSolutions a b c d
  | a == 0      = []
  | sign == -1  = [st - b'/(3*a')]
  | sign ==  0  = [st - b'/(3*a'), -(st/2) - b'/(3*a'), -(st/2) - b'/(3*a')]
  | sign ==  1  = [st - b'/(3*a')]
  | otherwise   = []
  where
    sign = cubicDiscSign q r
    s    = cubicS q r
    t    = cubicT q r
    st   = s + t
    q    = cubicQ a b c
    r    = cubicR a b c d
    a'   = fromRational a 
    b'   = fromRational b 
    c'   = fromRational c
    d'   = fromRational d


{- -----------------------------------------------------------------
 - Test Cases
 
 - -----------------------------------------------------------------
 -}

-- TODO: Add Test Cases for each of your functions below here

-- Helper functions tests:

-- cubicQ 1 2 3
-- 5 % 9
-- cubicR 1 2 3 4
-- (-35) % 27
-- cubicDiscSign (5 % 9) ((-35) % 27)
-- 1
-- cubicS (5 % 9) ((-35) % 27)
-- 0.4011 (approx)
-- cubicT (5 % 9) ((-35) % 27)
-- -1.385 (approx)



-- Main function tests:

-- edge case: a = 0 (the equation is not cubic)
-- cubicRealSolutions 0 2 3 4
-- []  -- empty list 

-- edge case: a = b = c = d = 0 (there are infinitely many solutions)
-- cubicRealSolutions 0 0 0 0
-- []  -- empty list 

-- edge case: zero discriminant (double or triple identical real root)
-- cubicRealSolutions 1 (-3) 3 (-1)
-- [1.0,1.0,1.0]  
-- cubicRealSolutions 1 (-6) 12 (-8)
-- [2.0,2.0,2.0]
-- cubicRealSolutions 1 (-7) 16 (-12)
-- [3.0,2.0,2.0]

-- positive discriminant (one real root)
-- cubicRealSolutions 1 0 0 (-2)
-- [1.2599210498948732]
-- cubicRealSolutions 1 0 1 1
-- [-0.6823278038280194]
-- cubicRealSolutions 1 0 (-1) 1
-- [-1.3247179572447458]





