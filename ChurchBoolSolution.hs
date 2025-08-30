-- Church's Booleans - Complete Solution
--
-- SI1001 Theory of Computation - Homework 1
-- Implementation of Church's encoding of Booleans using only lambda terms
--
-- Tested with GHC 9.12.2.
--
-- Creation date: 2025-08-25
--
-- Version 1.0

{-# LANGUAGE Haskell2010       #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE Rank2Types        #-}
{-# LANGUAGE TypeOperators     #-}

module Main where

-- We define the type of Church's Booleans.
type CB = forall a. a -> a -> a

-- A @show@ instance for printing Church's Booleans.
instance a ~ String => Show (a -> a -> a) where
  show cb = cb "cTrue" "cFalse"

-- The true value as a polymorphic function returning the first
-- argument.
-- cTrue ≡ λx.λy.x
cTrue :: CB
cTrue = \x y -> x

-- The false value as a polymorphic function returning the second
-- argument.
-- cFalse ≡ λx.λy.y
cFalse :: CB
cFalse = \x y -> y

-- The if_then_else using a Church's Boolean.
-- A Church Boolean is itself a selector function that chooses
-- between two arguments. When applied to two values, it returns
-- the first if true, the second if false.
cIf :: CB -> b -> b -> b
cIf b t f = b t f

-- Negation.
-- To negate a Church Boolean, we swap the order of its arguments.
-- If the boolean would select the first argument (true),
-- it now selects the second (false), and vice versa.
cNot :: CB -> CB
cNot b = \x y -> b y x

-- Conjunction (AND).
-- For AND: if the first boolean is true, return the second boolean;
-- if the first boolean is false, return false.
-- This implements the truth table: T∧T=T, T∧F=F, F∧T=F, F∧F=F
cAnd :: CB -> CB -> CB
cAnd b1 b2 = \x y -> b1 (b2 x y) y

-- Alternative implementation of conjunction using a different approach
-- This version uses the first boolean to choose between the second
-- boolean and false
cAnd1 :: CB -> CB -> CB
cAnd1 b1 b2 = b1 b2 cFalse

-- Another alternative implementation of conjunction
-- This version explicitly applies the boolean selection
cAnd2 :: CB -> CB -> CB
cAnd2 b1 b2 = b1 b2 (b1 cFalse cFalse)

-- Disjunction (OR).
-- For OR: if the first boolean is true, return true;
-- if the first boolean is false, return the second boolean.
-- This implements the truth table: T∨T=T, T∨F=T, F∨T=T, F∨F=F
cOr :: CB -> CB -> CB
cOr b1 b2 = \x y -> b1 x (b2 x y)

-- Alternative implementation of disjunction
cOr1 :: CB -> CB -> CB
cOr1 b1 b2 = b1 cTrue b2

-- Comprehensive testing suite
testing :: IO ()
testing = do
  putStrLn "=== Basic Church Boolean Operations ==="
  putStrLn $ "cIf cTrue 42 24 =\t\t" ++ show (cIf cTrue 42 24 :: Int)
  putStrLn $ "cIf cFalse cTrue cFalse =\t" ++ show (cIf cFalse cTrue cFalse)
  putStrLn $ "cNot cTrue =\t\t\t" ++ show (cNot cTrue)
  putStrLn $ "cAnd1 cTrue cFalse =\t\t" ++ show (cAnd1 cTrue cFalse)
  putStrLn $ "cAnd2 cTrue cFalse =\t\t" ++ show (cAnd2 cTrue cFalse)
  putStrLn $ "cOr cTrue cFalse =\t\t" ++ show (cOr cTrue cFalse)
  putStrLn ""
  putStrLn "=== Extended Test Suite ==="
  putStrLn "-- Negation Tests --"
  putStrLn $ "cNot cTrue =\t\t\t" ++ show (cNot cTrue)
  putStrLn $ "cNot cFalse =\t\t\t" ++ show (cNot cFalse)
  putStrLn $ "cNot (cNot cTrue) =\t\t" ++ show (cNot (cNot cTrue))
  putStrLn $ "cNot (cNot cFalse) =\t\t" ++ show (cNot (cNot cFalse))
  putStrLn ""
  putStrLn "-- Conjunction (AND) Tests --"
  putStrLn $ "cAnd cTrue cTrue =\t\t" ++ show (cAnd cTrue cTrue)
  putStrLn $ "cAnd cTrue cFalse =\t\t" ++ show (cAnd cTrue cFalse)
  putStrLn $ "cAnd cFalse cTrue =\t\t" ++ show (cAnd cFalse cTrue)
  putStrLn $ "cAnd cFalse cFalse =\t\t" ++ show (cAnd cFalse cFalse)
  putStrLn ""
  putStrLn "-- Alternative AND Implementation Tests --"
  putStrLn $ "cAnd1 cTrue cTrue =\t\t" ++ show (cAnd1 cTrue cTrue)
  putStrLn $ "cAnd1 cTrue cFalse =\t\t" ++ show (cAnd1 cTrue cFalse)
  putStrLn $ "cAnd1 cFalse cTrue =\t\t" ++ show (cAnd1 cFalse cTrue)
  putStrLn $ "cAnd1 cFalse cFalse =\t\t" ++ show (cAnd1 cFalse cFalse)
  putStrLn ""
  putStrLn $ "cAnd2 cTrue cTrue =\t\t" ++ show (cAnd2 cTrue cTrue)
  putStrLn $ "cAnd2 cTrue cFalse =\t\t" ++ show (cAnd2 cTrue cFalse)
  putStrLn $ "cAnd2 cFalse cTrue =\t\t" ++ show (cAnd2 cFalse cTrue)
  putStrLn $ "cAnd2 cFalse cFalse =\t\t" ++ show (cAnd2 cFalse cFalse)
  putStrLn ""
  putStrLn "-- Disjunction (OR) Tests --"
  putStrLn $ "cOr cTrue cTrue =\t\t" ++ show (cOr cTrue cTrue)
  putStrLn $ "cOr cTrue cFalse =\t\t" ++ show (cOr cTrue cFalse)
  putStrLn $ "cOr cFalse cTrue =\t\t" ++ show (cOr cFalse cTrue)
  putStrLn $ "cOr cFalse cFalse =\t\t" ++ show (cOr cFalse cFalse)
  putStrLn ""
  putStrLn "-- Alternative OR Implementation Tests --"
  putStrLn $ "cOr1 cTrue cTrue =\t\t" ++ show (cOr1 cTrue cTrue)
  putStrLn $ "cOr1 cTrue cFalse =\t\t" ++ show (cOr1 cTrue cFalse)
  putStrLn $ "cOr1 cFalse cTrue =\t\t" ++ show (cOr1 cFalse cTrue)
  putStrLn $ "cOr1 cFalse cFalse =\t\t" ++ show (cOr1 cFalse cFalse)
  putStrLn ""
  putStrLn "-- Complex Expression Tests --"
  putStrLn $ "cAnd (cOr cTrue cFalse) cTrue =\t" ++ 
             show (cAnd (cOr cTrue cFalse) cTrue)
  putStrLn $ "cOr (cAnd cTrue cFalse) cTrue =\t" ++ 
             show (cOr (cAnd cTrue cFalse) cTrue)
  putStrLn $ "cNot (cAnd cTrue cFalse) =\t" ++ 
             show (cNot (cAnd cTrue cFalse))
  putStrLn $ "cNot (cOr cFalse cFalse) =\t" ++ 
             show (cNot (cOr cFalse cFalse))

main :: IO ()
main = testing