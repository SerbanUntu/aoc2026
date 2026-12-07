[https://adventofcode.com/2026](https://adventofcode.com/2026)

# Advent of Code 2026

My solutions for AOC 2026, written in Lean.

## Running locally

First, you have to create a folder named `Data` in the root and supply the inputs from the AOC site. The source files expect them in the format `Data/input-1.txt`, etc.

Build the project.

```bash
lake build
```

Then, run the script for each day, specifying the part number (1 or 2).

```bash
lean --run Day1.lean 1
```
