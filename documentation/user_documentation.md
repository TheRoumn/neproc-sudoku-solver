# 1 **Sudoku solver - User documentation**

## 1.1 Description

This project helps with solving sudoku-like problems in **SWI-Prolog**. The main module is **sudoku_solver**. For more information about the modules, see the section [Modules and defined predicates](#2-modules-and-defined-predicates).

## 1.2 The definition of the problem

The problem must be defined as a list of lists of size $N^2{\times}N^2$, where $N\in\mathbb{N}$, and all the inner lists must be the same length as the outer (main) list. Every position in the problem must be either a natural number smaller than or equal to the chosen $N^2$ or a variable. All the variables must be different (each variable can be used at most once), so that there are no constraints other than the *row*, *column* and *subblock* ones.

### 1.2.1 Using predefined problems

To use the predefined problems, import the `problems` module with ```:- use_module(problems).``` See [Modules and defined predicates](#2-modules-and-defined-predicates) for all the available getter predicates.

Example usage:
```Prolog
:- use_module(problems).

?- problems:problem(1, P), maplist(writeln, P).

Output:
[1,_37186,_37192,8,_37204,4,_37216,_37222,_37228]
[_37240,2,_37252,_37258,_37264,_37270,4,5,6]
[_37300,_37306,3,2,_37324,5,_37336,_37342,_37348]
[_37360,_37366,_37372,4,_37384,_37390,8,_37402,5]
[7,8,9,_37438,5,_37450,_37456,_37462,_37468]
[_37480,_37486,_37492,_37498,_37504,6,2,_37522,3]
[8,_37546,1,_37558,_37564,_37570,7,_37582,_37588]
[_37600,_37606,_37612,1,2,3,_37636,8,_37648]
[2,_37666,5,_37678,_37684,_37690,_37696,_37702,9]
P = ...
```

or 

```Prolog
:- use_module(problems).

?- problems:solved_problem(correct, P), maplist(writeln, P).

Output:
[1,5,6,8,9,4,3,2,7]
[4,7,3,2,6,5,9,1,8]
[9,2,8,7,3,1,4,5,6]
[7,8,9,3,5,2,6,4,1]
[5,1,4,9,8,6,2,7,3]
[3,6,2,4,1,7,8,9,5]
[6,9,7,1,2,3,5,8,4]
[8,3,1,5,4,9,7,6,2]
[2,4,5,6,7,8,1,3,9]
P = ...
```


### 1.2.2 Defining your own problems

To define your own problems, follow the [problem definition](#12-the-definition-of-the-problem).

In short, create a list of lists where:
  - the size of the outer list is a square number (a number with an integer square root), so problems have size 1x1, 4x4, 9x9, 16x16 etc.
  - all inner lists have the same length as the outer list
  - every position in the inner lists is either:
    - a number from range [1, length of the outer list]
    - a variable different from all the other variables in the problem

Examples of **good** problems:
```Prolog
% consistent 4x4, all variables different, all numbers in range
P1 = [[_,_,_,1],
      [_,1,_,_],
      [_,_,1,_],
      [1,_,_,_]].

% consistent 9x9, all variables different, all numbers in range
P2 = [[1,_,_,_,_,_,_,_,_],
      [_,2,_,_,_,_,_,_,_],
      [_,_,3,_,_,_,_,_,_],
      [_,_,_,4,_,_,_,_,_],
      [_,_,_,_,5,_,_,_,_],
      [_,_,_,_,_,6,_,_,_],
      [_,_,_,_,_,_,7,_,_],
      [_,_,_,_,_,_,_,8,_],
      [_,_,_,_,_,_,_,_,9]].
```

Examples of **bad** problems:
```Prolog
% inconsistent shape: should be 4x4, but the rows differ in length
P1 = [[_,_,_,_],
      [_,_],
      [_,_,_],
      [_]].
      
% numbers out of range: 4x4 -> range [1, 4]
P2 = [[_,-1,_,5],
      [_,_,_,_],
      [_,_,_,6],
      [_,19,_,_]].

% the same variable _3000 is used in every free position
P3 = [[1, _3000, _3000, _3000], 
      [_3000, _3000, 1, _3000], 
      [_3000, 1, _3000, _3000], 
      [_3000, _3000, _3000, 1]].
```

## 2 Modules and defined predicates

All modules are defined in the corresponding `.pl` files.

 - **problems :** Module holding getter predicates for sudoku problems.
   - Exports: 
     - `problem_count(-N)` - Returns the highest problem number *N*.
     - `problem(+N, -P)` - Standard sudoku problem getter. *N* ranges from 0 to the number given by `problem_count/1`. Problem 0 is an empty 9x9 grid.
     - `empty_problem(+N, -P)` - Getter for an empty problem of size $N^2{\times}N^2$, where $N\in\mathbb{N}$. 
     - `solved_problem(+Correctness, -P)` - Returns a filled 9x9 grid *P* that is solved correctly or incorrectly, based on *+Correctness* $\in$ \{*correct*, *incorrect*\}.
 - **sudoku_solver :** Module holding an NxN sudoku solver with a labeler/printer predicate.
   - Exports:
     - `solve_sudoku(+P)` - Sudoku problem solver that applies the row, column and subblock constraints to the variables of the problem *P*.
     - `print_sudoku(+P)` - Sudoku problem *+P* labeler/printer that uses some default labeling options.
     - `print_sudoku(+P, +Ops)` - Sudoku problem *+P* labeler/printer with labeling options *+Ops* as parameter.

## 3 Usage

### 3.1 Installation and importing

The modules can be imported with:

```Prolog
:- use_module(problems).
:- use_module(sudoku_solver).
```

or you can import specific predicates using the use_module/2 predicate:

```Prolog
:- use_module(problems, [problem/2 as sudoku_problem, problem_count/1]).
:- use_module(sudoku_solver, [solve_sudoku/1 as solver, print_sudoku/1 as printer]).
```
### 3.2 Example usage

Once the modules are imported, you can use the solve_sudoku/1 predicate in two ways:

- As a solver for an unsolved problem:

```Prolog
?- problem_count(C), N = 1, C >= N, problem(N, Problem), solve_sudoku(Problem), print_sudoku(Problem).
[1,5,6,8,9,4,3,2,7]
[9,2,8,7,3,1,4,5,6]
[4,7,3,2,6,5,9,1,8]
[3,6,2,4,1,7,8,9,5]
[7,8,9,3,5,2,6,4,1]
[5,1,4,9,8,6,2,7,3]
[8,3,1,5,4,9,7,6,2]
[6,9,7,1,2,3,5,8,4]
[2,4,5,6,7,8,1,3,9]
Problem = ...
```

- Or as a solution checker for your solution:
  - which either prints the solution and succeeds

```Prolog
?- problems:solved_problem(correct,Solution), solve_sudoku(Solution), print_sudoku(Solution).
[1,5,6,8,9,4,3,2,7]
[4,7,3,2,6,5,9,1,8]
[9,2,8,7,3,1,4,5,6]
[7,8,9,3,5,2,6,4,1]
[5,1,4,9,8,6,2,7,3]
[3,6,2,4,1,7,8,9,5]
[6,9,7,1,2,3,5,8,4]
[8,3,1,5,4,9,7,6,2]
[2,4,5,6,7,8,1,3,9]
Solution = ...
```
  - or fails if the constraints cannot be satisfied
```Prolog
?- problems:solved_problem(incorrect,Solution), solve_sudoku(Solution), print_sudoku(Solution).
false.
```