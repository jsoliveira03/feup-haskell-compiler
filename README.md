# Compiler & Interpreter for an Imperative Language — Haskell

Implementation of a **compiler and interpreter** for a simple imperative language, built entirely in **Haskell**, developed for the Functional and Logic Programming (PFL) course at [FEUP](https://www.fe.up.pt/).

## Overview

The project is split into two parts:

**Part 1 — Assembler / Low-Level Machine**  
A stack-based virtual machine that executes a custom instruction set (`Code`). It maintains an evaluation stack and a variable storage.

**Part 2 — Parser & Compiler**  
A parser for a simple imperative language (arithmetic expressions, boolean conditions, `if-then-else`, `while`) that compiles source programs down to the instruction set of Part 1.

## Instruction Set

```haskell
data Inst =
  Push Integer | Add | Mult | Sub | Tru | Fals | Equ | Le | And | Neg
  | Fetch String | Store String | Noop
  | Branch Code Code | Loop Code Code
```

## How to Run

Requires [GHC](https://www.haskell.org/ghc/).

```bash
cd src
ghci main.hs
```

## Project Structure

```
src/
└── main.hs     # Assembler, parser, compiler and test suite
README.md
```

## Group

- José Pedro Soares de Oliveira — 50%
- Pedro de Teixeira Lopes Basílio Plácido — 50%
