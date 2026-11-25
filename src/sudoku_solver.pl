%% Main module of the project. Exports the solve_sudoku/1 and print_sudoku/1,2 predicates.
:- module(sudoku_solver, [ solve_sudoku/1, print_sudoku/1, print_sudoku/2 ]).

% importing user modules
:- use_module(utils).
:- use_module(library(clpfd)).

%% True if N is squared. In other words the square root of N is an Integer.
is_squared(N) :- Root is sqrt(N), Floor is floor(Root), Floor =:= Root.

%% Returns the side length of a sudoku subblock. (9x9) -> (3x3) subblock, (16x16) -> (4x4) subblock
get_subblock_size(N, R) :- Root is sqrt(N), R is floor(Root).

%% Splits Lists into groups of N rows and constrains the values in each group (one subblock) to be different.

recursive_take_n(_, []).
recursive_take_n(N, Lists) :-
    take(N, Lists, Subblock),
    append(Subblock, Flat),
    all_distinct(Flat),
    drop(N, Lists, Rest),
    recursive_take_n(N, Rest).

%% Constrains every subblock of the sudoku to contain different numbers.
%% Stops when all columns have been processed, i.e. all rows are empty.
block_constraint(_, L) :- 
    append(L, Flat),
    length(Flat, 0).
block_constraint(N, Problem) :-
    maplist(take(N), Problem, Heads),
    recursive_take_n(N, Heads),
    maplist(drop(N), Problem, Rests),
    block_constraint(N,Rests).

%% Applies all constraints to the given Problem: no row, column or subblock may contain a number more than once.
solve_sudoku(Problem) :-
    length(Problem, N),
    is_squared(N),                          % <-- sudoku only works with square numbers 4, 9, 16..
    maplist(same_length(Problem), Problem),
    transpose(Problem, Transposed),
    length(Transposed, N),
    append(Problem, Vars), Vars ins 1..N,   % <-- every cell is in range 1..N
    maplist(all_distinct, Problem),         % <-- row constraint
    maplist(all_distinct, Transposed),      % <-- column constraint
    get_subblock_size(N, Ss),
    block_constraint(Ss, Problem).          % <-- subblock constraint

%% Labels and prints the sudoku.
print_sudoku(Problem) :- maplist(labeling([ff]), Problem), maplist(writeln, Problem).
print_sudoku(Problem, LabelingOptions) :- maplist(labeling(LabelingOptions), Problem), maplist(writeln, Problem).