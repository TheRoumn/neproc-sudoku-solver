# **1 Sudoku-solver - developer documentation**

- Author: Roman Kaňa
- Year: 2022/2023
- Subject: [Non-procedural Programming [NPRG005]](https://is.cuni.cz/studium/predmety/index.php?do=predmet&kod=NPRG005)

## **1.1 Assignment**

Create a Prolog program with predicates that solve sudoku problems of size $N^2{\times}N^2$, where $N\in\mathbb{N}$.


## **1.2 Scope**

The goal of this project is a simple SWI-Prolog module that helps the user solve sudoku problems of size $N^2{\times}N^2$, where $N\in\mathbb{N}$. If you want to use the modules as a user, see the [**user documentation**](/documentation/user_documentation.md).

## **1.3 Future work**

 - Problems:
   - Fix the 'Predicate ... not defined' warnings. 
   - Define a predicate for getting a random NxN sudoku problem.
 - Sudoku_solver:
   - Find a better way of checking whether a list is empty.
   - Support custom problem domains instead of the static 1..$N^2$.
 - Add tests for correctness and execution time into test.pl file.
  
# **2 Description**

## **2.1 The definition of the problem**

The problem must be defined as a list of lists of size $N^2{\times}N^2$, where $N\in\mathbb{N}$, and all the inner lists must be the same length as the outer (main) list. Every position in the problem must be either a natural number smaller than or equal to the chosen $N^2$ or a variable. All the variables must be different (each variable can be used at most once), so that there are no constraints other than the *row*, *column* and *subblock* ones.

To use the predefined problems or to define your own, take the predicates in [problems.pl](../src/problems.pl) as examples, together with the [problem definition](#21-the-definition-of-the-problem) above.

## **2.2 File structure**

 - ### 2.2.1 Source files '/src'
   Directory holding all the .pl source files.
   - **problems.pl :** Module holding getter predicates for sudoku problems.
     - Exports: 
       - `problem/2` - Standard sudoku problem getter.
       - `problem_count/1` - Defined problem count getter.
       - `empty_problem/2` - Getter for an empty problem of size $N^2{\times}N^2$, where $N\in\mathbb{N}$.
       - `solved_problem/2` - Returns a filled 9x9 grid that is solved either correctly or incorrectly.
   - **sudoku_solver.pl :** Module holding an NxN sudoku solver with a labeler/printer predicate.
     - Exports:
       - `solve_sudoku/1` - Sudoku problem solver.
       - `print_sudoku/1` - Sudoku problem labeler/printer that uses some default labeling options.
       - `print_sudoku/2` - Sudoku problem labeler/printer with labeling options as parameter.
   - **test.pl :**  Test script. Its `all_test/0` predicate solves the predefined problems 1 and 2.
   - **utils.pl :**  Module holding some utility predicates for better code clarity.
     - Exports: `take/3`, `drop/3`
  
 - ### 2.2.2 Documentation '/documentation'
   - **dev_documentation.md :** Developer documentation markdown file.
   - **user_documentation.md :** User documentation markdown file.

# **3 Requirements**

## **3.1 Software**

SWI-Prolog needs to be installed.

## **3.2 Additional libraries**

The project uses the CLP(FD) library, which comes with SWI-Prolog.

# **4 Contributions**

The project is complete, but contributions are welcome.