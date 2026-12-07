# advent-of-code-2026

A collection of my [2026 Advent of Code](https://adventofcode.com/2026) problem solutions

All content in this repository is licensed under [AGPL-3.0](LICENSE), the full text of which can be found [here](AGPL-3.0.md).

## Overview

All puzzle-solving code is located in `src`, and is self-contained. One day of puzzles per file, one file per day of puzzles.  
Code is intended to be run using a Haskell interpreter of the user's choice. The functions that need to be run to solve each puzzle are marked in each file, and are also listed below.

Puzzle inputs are not provided, per [Advent of Code copyright guidelines](https://adventofcode.com/2026/about#faq_copying). If you'd like to try out the code in this repository yourself, you should generate your own input files on the Advent of Code website.

## Code Breakdown

**DAY 01 (Dusty Shed)**: [`01-dusty-shed.hs`](src/01-dusty-shed.hs)
- Part 1: [`getTopThree`](src/01-dusty-shed.hs#L9)
- Part 2: [`getBottomThree`](src/01-dusty-shed.hs#L24)

**DAY 02 (Fulminating Farmland)**: [`02-farmland.hs`](src/02-farmland.hs)
- Part 1: [`travel`](src/02-farmland.hs#L6)
- Part 2: [`travelGreedy`](src/02-farmland.hs#L16)

**DAY 03 (Foggy Forest)**: [`03-forest.hs`](src/03-forest.hs)
- Part 1: [`findAlignedSquares`](src/03-forest.hs#L4)
- Part 2: [`findSquares`](src/03-forest.hs#L15) (SLOW, but correct)

**DAY 04 (Perilous Pier)**: [`04-pier.hs`](src/04-pier.hs)
- Part 1: [`replaceBarcodes`](src/04-pier.hs#L6)
- Part 2: [`replaceFullBarcode`](src/04-pier.hs#L17)

**DAY 05 (Rhythmic Factory)**: [`05-factory.hs`](src/05-factory.hs)
- Part 1: [`threeButtonNumbers`](src/05-factory.hs#L6)
- Part 2: [`reachableNumbers`](src/05-factory.hs#L21)

**DAY 06 (Obscured Airfield)**: [`06-airfield.hs`](src/06-airfield.hs)
- Part 1: [`findMiddleLight`](src/06-airfield.hs#L10)
- PArt 2: [`findLightPosition`](src/06-airfield.hs#L32) (INCOMPLETE)
