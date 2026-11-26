# Sudoku Solver in Prolog

A sudoku solver for grids of size $N^2{\times}N^2$ (4x4, 9x9, 16x16, ...), written in **SWI-Prolog** using constraint logic programming over finite domains (**CLP(FD)**).

Instead of describing a search algorithm step by step, the program states the rules of sudoku as constraints and lets Prolog find values that satisfy them.

## What you can use it for

- **Solve a puzzle:** leave the unknown cells as `_` and get them filled in.
- **Check a solution:** pass a filled grid, and the query fails if it breaks a rule.
- **Use it in your own program:** import the `sudoku_solver` module.

## Getting started

You need [SWI-Prolog](https://www.swi-prolog.org/). The CLP(FD) library comes with it.

```bash
git clone https://github.com/TheRoumn/neproc-sudoku-solver.git
cd neproc-sudoku-solver/src
swipl
```

Then load the modules:

```prolog
?- use_module(sudoku_solver), use_module(problems).
```

## Examples

### Solve a predefined 9x9 puzzle

The puzzle `problem(1, P)`, with `_` marking the empty cells:

```
1 _ _ | 8 _ 4 | _ _ _
_ 2 _ | _ _ _ | 4 5 6
_ _ 3 | 2 _ 5 | _ _ _
------+-------+------
_ _ _ | 4 _ _ | 8 _ 5
7 8 9 | _ 5 _ | _ _ _
_ _ _ | _ _ 6 | 2 _ 3
------+-------+------
8 _ 1 | _ _ _ | 7 _ _
_ _ _ | 1 2 3 | _ 8 _
2 _ 5 | _ _ _ | _ _ 9
```

```prolog
?- problem(1, P), solve_sudoku(P), print_sudoku(P).
[1,5,6,8,9,4,3,2,7]
[9,2,8,7,3,1,4,5,6]
[4,7,3,2,6,5,9,1,8]
[3,6,2,4,1,7,8,9,5]
[7,8,9,3,5,2,6,4,1]
[5,1,4,9,8,6,2,7,3]
[8,3,1,5,4,9,7,6,2]
[6,9,7,1,2,3,5,8,4]
[2,4,5,6,7,8,1,3,9]
P = ...
```

### Solve your own puzzle

```prolog
?- P = [[2,_,_,1],
        [_,_,2,_],
        [_,3,_,_],
        [4,_,_,_]],
   solve_sudoku(P), print_sudoku(P).
[2,4,3,1]
[3,1,2,4]
[1,3,4,2]
[4,2,1,3]
P = ...
```

### Check a solution

```prolog
?- solved_problem(incorrect, P), solve_sudoku(P).
false.
```

## Puzzle format

A puzzle is a list of rows:

- The number of rows must be a square number (4, 9, 16, ...).
- Every row must be as long as the number of rows.
- Each cell is either a number from 1 to the side length, or an unbound variable. Use `_` for empty cells, so that each one is a separate variable.

## How it works

`solve_sudoku/1` checks the shape of the grid and then posts these constraints:

1. Every cell lies in the range `1..Size`, where `Size` is the side length.
2. All values in each row are different (`all_distinct/1`).
3. All values in each column are different. The columns are obtained with `transpose/2`.
4. All values in each block are different. The solver cuts a vertical strip of $N$ columns off the grid, splits it into groups of $N$ rows, checks each block, and repeats on the remaining columns.

`solve_sudoku/1` only narrows down the possible values. `print_sudoku/1` then assigns concrete values (labeling with the *first-fail* strategy) and prints the grid. `print_sudoku/2` lets you choose the labeling options.

## Project structure

| Path | Contents |
| --- | --- |
| [`src/sudoku_solver.pl`](src/sudoku_solver.pl) | The solver and printing predicates |
| [`src/problems.pl`](src/problems.pl) | Predefined puzzles, solved grids and an empty grid generator |
| [`src/utils.pl`](src/utils.pl) | List helpers such as `take/3` and `drop/3` |
| [`src/test.pl`](src/test.pl) | Script that solves the predefined puzzles (`swipl test.pl`, then `?- all_test.`) |
| [`documentation/`](documentation) | User and developer documentation |

## Documentation

- [User documentation](documentation/user_documentation.md): predicates and usage
- [Developer documentation](documentation/dev_documentation.md): assignment, file structure and possible future work

## Known limitations

- Cell values are always `1..Size`. Custom domains are not supported.
- Labeling is done one row at a time, so the first-fail strategy only chooses among the cells of the current row.
- There are no automated tests that compare results with expected solutions.
- Performance on large grids has not been measured.

## University context

Created in the academic year 2022/2023 for the course [Non-procedural Programming (NPRG005)](https://is.cuni.cz/studium/predmety/index.php?do=predmet&kod=NPRG005) at Charles University.

## AI usage

The original project was written in 2022/2023. In 2026, I used Claude Code (Claude Sonnet 5.5) to review the repository, write this README, correct the documentation and comments, and remove unused code. The solving logic was not changed.

## License

Released under the [MIT License](LICENSE).
