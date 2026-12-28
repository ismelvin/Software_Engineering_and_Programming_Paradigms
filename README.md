# Martian Chess – Haskell Implementation

A Haskell implementation of the game logic for a modified variant of **Martian Chess**, developed as part of the 6 ECTS module *Software Engineering and Programming Paradigms (German: Softwaretechnik und Programmierparadigmen)* at the Technische Universität Berlin (Winter Semester 2025/26).

## Project Overview

The assignment involved implementing the core game logic for Martian Chess, an abstract strategy game played on a board of 32 squares divided into two player zones.

Unlike traditional chess, pieces change ownership when they cross the central channel. The game features three piece types:

- **Pawn:** Moves exactly one square diagonally.
- **Drone:** Moves horizontally or vertically, with movement range determined by the number of pieces in the corresponding direction.
- **Queen:** Moves any distance horizontally, vertically or diagonally.

The implementation also covers captures, piece combinations, scoring, move validation and game termination.

## Implementation

The assignment was implemented in Haskell and focused on two main modules:

- `Board.hs` – Board representation, FEN validation, and conversion between board states and FEN notation.
- `Logic.hs` – Legal move generation, move execution, captures, scoring and winner determination.

## Testing

Unit tests were written using **HSpec** to verify the game logic and measure Haskell program coverage.

The assignment also included automated validation and testing through the university's GitLab CI runner.

## Technologies

- Haskell
- Stack
- HSpec
- Git / GitLab CI

## Test Commands:
- Run all tests: stack test
- Run validation tests: stack test martian-chess:validate
- Run unit tests: stack test martian-chess:units
- Run tests with coverage report: stack test martian-chess:units --coverage

## Building Commands
- stack build
- stack clean

---

*University coursework – Technische Universität Berlin, Winter Semester 2025/26.*
