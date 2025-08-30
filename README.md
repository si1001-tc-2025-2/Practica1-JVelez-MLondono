# Church's Encoding of Booleans - Homework 1

## Student Information

**Full Name:** 
Juan Jose Velez Garcia
Miguel Angel Londoño Rios

## System Information

- **Operating System** Windows 11 Version 24H2

- **GHC Version:** 9.6.7 (tested with runghc)

## Resources Used

- Course materials and lecture notes on lambda calculus
- Haskell documentation for language extensions
- Church encoding theory from theoretical computer science literature
AIs / Tools
ChatGPT /Claude Sonnet 4

## Project Description

This project implements Church's encoding of Booleans in Haskell using only
lambda terms, without using the built-in Bool data type, if-then-else
keywords, or case expressions.

## Files

- `ChurchBool.hs` - Original template file with incomplete implementations
- `ChurchBoolSolution.hs` - Complete solution with all functions implemented
- `explanation.md` - Detailed explanation of the implementation and test results

## Running the Code

To run the solution:

```bash
runghc ChurchBoolSolution.hs
```

Or compile and run:

```bash
ghc ChurchBoolSolution.hs -o hw1
./hw1
```

## Implementation Summary

The solution implements the following Church-encoded Boolean operations:
- `cTrue` and `cFalse` - Basic Church Boolean values
- `cIf` - Conditional selection using Church Booleans
- `cNot` - Logical negation
- `cAnd` - Logical conjunction (with multiple implementations)
- `cOr` - Logical disjunction (with multiple implementations)

All implementations use only lambda calculus principles without any built-in
Boolean operations.
