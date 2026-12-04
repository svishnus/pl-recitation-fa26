/*
================================================================================
  Recitation 11: Nondeterminism and Logic Programming
================================================================================

Last week, nondeterminism was an *effect*: `flip` jumped to a handler, and the
handler resumed it once with #t and once with #f to collect every result. In
Prolog, nondeterminism is built into the language. A query can have many
answers, and Prolog finds them by searching: depth first, trying clauses top to
bottom and goals left to right, and backtracking when something fails.

Today we use Prolog (SWI-Prolog) to write an interpreter for a small language
with a nondeterministic `flip` operator.

Setup: no install needed. Open https://swish.swi-prolog.org/, click
"Program", and paste this whole file into the left pane. Type queries into
the box at the bottom right and press Enter (or click "Run!"):

    run("(+ 1 2)", R).

If there might be more answers, SWISH shows a "Next" button. Click it to ask
for the next answer. `false` means there are no more.

To collect every answer into a list at once:

    findall(R, run("(+ 1 2)", R), Rs).

Syntax of our language:

    e ::= <integer> | #t | #f | flip
        | (+ e e) | (- e e) | (* e e)
        | (= e e) | (< e e)
        | (if e e e)

`flip` can also be written `(flip)`.
*/

:- use_module(library(dcg/basics)).
:- discontiguous eval/2.

% eval(Expr, Val): Expr evaluates to Val.
%
% Arithmetic and comparisons only work on integers. The integer/1 checks make
% an ill-typed program fail (no answer) instead of throwing an error.

% Literals
eval(int(N), N) :-
    integer(N).

eval(bool('#t'), '#t').
eval(bool('#f'), '#f').

% Arithmetic
eval(add(E1, E2), Val) :-
    eval(E1, V1),
    eval(E2, V2),
    integer(V1), integer(V2),
    Val is V1 + V2.

eval(sub(E1, E2), Val) :-
    eval(E1, V1),
    eval(E2, V2),
    integer(V1), integer(V2),
    Val is V1 - V2.

eval(mul(E1, E2), Val) :-
    eval(E1, V1),
    eval(E2, V2),
    integer(V1), integer(V2),
    Val is V1 * V2.

% Comparisons
eval(eq(E1, E2), Res) :-
    eval(E1, V1),
    eval(E2, V2),
    integer(V1), integer(V2),
    ( V1 =:= V2 -> Res = '#t' ; Res = '#f' ).

% Exercise 1: Implement `lt`.
%
%   run("(< 1 2)", R).          R = '#t'
%   run("(< 2 1)", R).          R = '#f'
%   run("(< #t 1)", R).         false
%
% eval(lt(E1, E2), Res) :- ...

% Exercise 2: Implement `if`.
%
%   run("(if (< 1 2) 10 20)", R).    R = 10
%   run("(if #f 10 20)", R).         R = 20
%   run("(if 5 10 20)", R).          What should happen here?
%
% eval(if(Cond, Then, Else), Val) :- ...

% Exercise 3: Implement `flip`, a nondeterministic choice that evaluates to
% '#t' or '#f'.
%
%   run("flip", R).                  R = '#t' ; R = '#f'
%   run("(if flip 1 2)", R).         R = 1 ; R = 2
%
% Before running it, predict every answer to this query, in order:
%
%   run("(+ (if flip 1 2) (if flip 10 20))", R).
%
% Then check your prediction with findall/3.
%
% eval(flip, ...) :- ...

% run(Source, Result): parse the string Source, then evaluate it.
run(Source, Result) :-
    parse(Source, AST),
    eval(AST, Result).

/*
Appendix: Parsing

Despite its strange look and feel, Prolog is just as expressive as
conventional languages. As a demonstration, here is a parser for our language
written in Prolog itself, using definite clause grammars (DCGs).
*/

% Entry point: parses a string or atom into an AST.
% The grammar is unambiguous, so once/1 stops after the first parse. Without
% it, Prolog would offer to look for more parses, and even deterministic
% programs would show a "Next" button.
parse(Input, AST) :-
    string_codes(Input, Codes),
    once(phrase((blanks, expr(AST), blanks), Codes)).

% Expressions
expr(int(N))     --> integer(N).
expr(bool('#t')) --> "#t".
expr(bool('#f')) --> "#f".
expr(flip)       --> "flip".
expr(AST)        --> "(", blanks, form(AST), blanks, ")".

% Compound forms inside parentheses
form(flip)           --> "flip".
form(add(E1, E2))    --> "+",  blanks_1, expr(E1), blanks, expr(E2).
form(sub(E1, E2))    --> "-",  blanks_1, expr(E1), blanks, expr(E2).
form(mul(E1, E2))    --> "*",  blanks_1, expr(E1), blanks, expr(E2).
form(eq(E1, E2))     --> "=",  blanks_1, expr(E1), blanks, expr(E2).
form(lt(E1, E2))     --> "<",  blanks_1, expr(E1), blanks, expr(E2).
form(if(C, T, E))    --> "if", blanks_1, expr(C),  blanks, expr(T), blanks, expr(E).

% At least one whitespace character
blanks_1 --> blank, blanks.
