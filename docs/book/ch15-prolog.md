# The Prolog Tool Kit

*In this chapter you will learn how Prolog lives inside NeoGenera: how to enter and run it, how to write and compile programs in the editor, how the engine behaves (cut, negation, the database, errors, arithmetic, text), how to write grammars with definite clause grammars, how to solve puzzles by search, how to trace a proof, and how Prolog and Lisp call each other. Every transcript below was produced by running the Tool Kit; nothing is idealised.*

## Why Prolog in a Lisp machine?

Lisp and Prolog have a long shared history, and the Symbolics machines shipped a Prolog for good reasons. Prolog is the best tool there is for a certain class of problem: anything that looks like "find the values that make these relations true". Search, parsing, rule-based reasoning, symbolic manipulation and configuration problems are all shorter and clearer in Prolog than in a procedural language. Lisp is the better tool for almost everything else. The point of the Prolog Tool Kit is that you do not have to choose.

The design decision that matters most is that the Tool Kit is not a separate Prolog program glued on through a foreign interface. It is a Prolog *engine written in Lisp*, inside the same image as your editor, your Listener and your data. Concretely:

* A Prolog integer is a Lisp integer, of any size. `X is 2**200` is exact.
* A Prolog float is a Lisp double. A Prolog string is a Lisp string.
* A Prolog atom is a Lisp symbol (in a private package, so atoms do not collide with your Lisp symbols).
* The Prolog database lives in the image. When you save a world, your predicates are saved with it.
* Prolog can call any Lisp function with `lisp_call/3`, and Lisp can ask Prolog questions with `prolog:query` and take the answers as ordinary Lisp lists.

The Tool Kit contains an Edinburgh/ISO-style Prolog with the usual built-ins, a library (lists, `maplist`, `foldl`, pairs, ordered sets, association lists, lambda expressions, `must_be/2`), definite clause grammars, a four-port tracer, the Listener commands, and a PROLOG mode for the editor. What it does not contain is equally worth knowing up front: no modules, no tabling, no coroutining (`freeze/2`) or constraint solving (no CLP(FD)), no dicts and no threads. We will meet those limits when they affect a design.

## A first session

At the Listener, type `:prolog`. The prompt changes to `?-` and you are talking to the Prolog top level. Anything you type there is a query: a goal ending in a full stop. Here is a session that creates facts with `assertz` and then asks about them. The transcripts in this chapter show the query after the `?-` prompt, then the system's reply.

```text
?- assertz(parent(tom, bob)), assertz(parent(tom, liz)), assertz(parent(bob, ann)).
true.
?- parent(tom, X).
X = bob ;
X = liz.
?- parent(P, ann), parent(G, P).
P = bob,
G = tom .
?- X is 2**200.
X = 1606938044258990275541962092341162602522202993782792835301376.
?- parent(zed, _).
false.
?- foo(1).
ERROR: Unknown procedure: foo/1
```

(The second query shows the `;` convention: after an answer that may not be the last, the top level waits for a line. Typing `;` asks for the next answer; anything else, including just Return, accepts the answer and stops. That is why the first of these answers ends in `;` and the last in `.`.)

Look at the third answer: `G = tom .` ends in ` .` with a space. That is not a typo. It means "this is an answer, but the proof left a choicepoint behind", so there might be more solutions; you stopped asking. A full stop with no space means the proof was deterministic: no alternatives remain. This small detail is a useful diagnostic. If you expected a predicate to be deterministic and its answers end with ` .`, you probably have a clause that should have been cut, or a first argument that does not let the engine tell the clauses apart.

To leave, type `halt.`; you are back at the Listener.

> **Tip** You do not have to enter the top level to run a single query. `:Prolog Query parent(tom, X)` runs a goal from the Listener and prints up to a hundred answers. It prints every answer, one block per solution, and prints `false` if there were none.

### Programs live in files

Typing facts with `assertz` is fine for experiments, but real programs live in files. Open a file whose name ends in `.pl`, `.pro` or `.prolog`:

```text
:edit family.pl
```

The mode line shows **(PROLOG)**, which means the editor has selected PROLOG mode for the buffer (more on this later in the chapter). Type in the family tree:

```prolog
% family.pl -- family relations: facts, rules, recursion and findall.

parent(tom, bob).
parent(tom, liz).
parent(bob, ann).
parent(bob, pat).
parent(pat, jim).

male(tom).  male(bob).  male(jim).
female(liz).  female(ann).  female(pat).

father(X, Y) :- parent(X, Y), male(X).
mother(X, Y) :- parent(X, Y), female(X).

grandparent(X, Z) :-
    parent(X, Y),
    parent(Y, Z).

sibling(X, Y) :-
    parent(P, X),
    parent(P, Y),
    X \== Y.

ancestor(X, Y) :- parent(X, Y).
ancestor(X, Y) :- parent(X, Z), ancestor(Z, Y).

descendants(X, Ds) :- findall(D, ancestor(X, D), Ds).

% How many generations separate an ancestor from a descendant?
generations(X, X, 0).
generations(X, Y, N) :-
    parent(X, Z),
    generations(Z, Y, N0),
    N is N0 + 1.
```

Press `C-c C-b` to compile the buffer. The echo area reports how many clauses were compiled (this file has 20). From the Listener, `:Consult Prolog family.pl` does the same thing. (`:Compile Prolog` and `:Load Prolog` are synonyms.) From Lisp, it is `(prolog:consult "family.pl")`, which returns the clause count and a list of warnings.

```text
:Consult Prolog family.pl
family.pl consulted, 20 clauses
:Show Prolog Predicates
parent/2  5 clauses
male/1  3 clauses
female/1  3 clauses
father/2  1 clause
mother/2  1 clause
grandparent/2  1 clause
sibling/2  1 clause
ancestor/2  2 clauses
descendants/2  1 clause
generations/3  2 clauses
```

Now ask questions. A predicate with fixed arguments is a yes/no question, a predicate with unbound variables is a request to *find* values:

```text
?- grandparent(tom, W).
W = ann .
?- grandparent(G, C).
G = tom,
C = ann ;
G = tom,
C = pat ;
G = bob,
C = jim .
?- sibling(ann, X).
X = pat .
?- ancestor(tom, jim).
true .
?- ancestor(jim, tom).
false.
?- descendants(tom, Ds).
Ds = [bob, liz, ann, pat, jim].
?- generations(tom, jim, N).
N = 3 .
```

Notice that the same predicate answers questions in several directions. `grandparent(tom, W)` finds grandchildren; `grandparent(G, ann)` would find grandparents; `grandparent(G, C)` enumerates the whole relation. In a procedural language you would write one function per direction. In Prolog you write the relation once.

### What is going on: unification and backtracking

Two ideas carry everything else in the language.

**Unification** is two-way pattern matching. `parent(tom, X)` unifies with the fact `parent(tom, bob)` by binding `X = bob`. Unification works on whole structures, so `f(A, g(B))` unifies with `f(1, g(2))` giving `A = 1, B = 2`, and the same variable appearing twice forces its two positions to be equal: `f(Y, Z, Y)` only unifies with terms whose first and third arguments are equal.

**Backtracking** is how Prolog searches. To answer `grandparent(G, C)`, the engine tries the first clause of `grandparent/2`, then the first `parent/2` fact that matches, then the first fact for the second `parent/2` goal that matches. When a goal fails, the engine goes back to the most recent choice and tries the next alternative. When you type `;` at the top level, you are telling the engine to *pretend the last answer failed* and carry on searching.

The built-in `listing/1` shows a predicate as the system stored it, in a standard layout with variables renamed `A`, `B`, ...:

```text
?- listing(sibling/2).
sibling(A, B) :-
    parent(C, A),
    parent(C, B),
    A\==B.

true.
```

## Collecting answers

A query gives you answers one at a time; often you want them all at once, as a list. There are three tools for it.

`findall/3` collects a template for every solution:

```text
?- findall(X-Y, parent(X, Y), L).
L = [tom-bob, tom-liz, bob-ann, bob-pat, pat-jim].
```

`setof/3` also removes duplicates and sorts. The `Y^` prefix says "there exists a Y; do not group by it":

```text
?- setof(X, Y^parent(X, Y), Ps).
Ps = [bob, pat, tom].
```

`bagof/3` groups by the free variables of the goal. Without `^`, it produces one answer per distinct value of `P`:

```text
?- bagof(C, parent(P, C), Cs).
P = bob,
Cs = [ann, pat] ;
P = pat,
Cs = [jim] ;
P = tom,
Cs = [bob, liz].
```

That grouping behaviour is what makes `bagof` and `setof` dangerous for beginners, and it is why `findall` is usually what you want. If there are no solutions, `findall` returns `[]` while `bagof` and `setof` fail.

For counting and summing, `aggregate_all/3` is more direct:

```text
?- aggregate_all(count, parent(_, _), N).
N = 5.
```

It also supports `sum(Expr)`, `max(Expr)`, `min(Expr)`, `bag(T)` and `set(T)`.

Finally `forall/2` expresses "for all solutions of the first goal, the second goal holds". It is just a double negation, `\+ (C, \+ A)`, and it is the right tool for checking a property over every solution:

```text
?- forall(parent(X, _), (male(X) ; female(X))).
true.
?- forall(parent(X, _), male(X)).
false.
```

## Lists and recursion

Prolog has no loops. Everything repeated is recursion, and the natural data structure is the list. A list is either `[]` or `[Head|Tail]`. Writing predicates over lists is a matter of stating, for each shape, what is true. Create `lists.pl` and enter these:

```prolog
% lists.pl -- list processing from first principles
my_length([], 0).
my_length([_|T], N) :- my_length(T, N0), N is N0 + 1.

my_append([], L, L).
my_append([H|T], L, [H|R]) :- my_append(T, L, R).

my_reverse(L, R) :- rev(L, [], R).
rev([], Acc, Acc).
rev([H|T], Acc, R) :- rev(T, [H|Acc], R).

my_member(X, [X|_]).
my_member(X, [_|T]) :- my_member(X, T).
```

Read the first predicate aloud: "the length of the empty list is 0; the length of a list with tail `T` is `N` if the length of `T` is `N0` and `N` is `N0 + 1`." It is a *definition*, not an algorithm. The same definition runs in more than one direction. Ask it to *split* a list:

```text
?- my_append(X, Y, [1,2,3]).
X = [],
Y = [1, 2, 3] ;
X = [1],
Y = [2, 3] ;
X = [1, 2],
Y = [3] ;
X = [1, 2, 3],
Y = [] .
?- my_reverse([1,2,3,4], R).
R = [4, 3, 2, 1].
```

`my_reverse` uses an **accumulator**: `rev/3` carries the reversed-so-far list in its second argument. That makes it linear rather than quadratic, and, since each call is the last goal of its clause and the first argument distinguishes `[]` from `[H|T]`, it is also deterministic. The Tool Kit looks at the first argument of every clause to avoid leaving choicepoints, which is why `my_reverse` answers end in a plain `.`.

> **Note** First-argument indexing is why argument order matters in Prolog. Put the argument that is usually bound, and that distinguishes the clauses, first. `my_length(List, N)` is deterministic when `List` is bound; a version `len(N, List)` would leave choicepoints.

The system supplies the usual list library, so you will rarely write these yourself. `append/3`, `member/2`, `reverse/2`, `nth0/3`, `nth1/3`, `last/2`, `sum_list/2` (and `sumlist/2`), `max_list/2`, `min_list/2`, `msort/2`, `sort/2`, `sort/4`, `permutation/2`, `flatten/2`, `delete/3`, `subtract/3`, `union/3`, `intersection/3`, `list_to_set/2`, `numlist/3`, `select/3`, `nextto/3` and `keysort/2` are all there:

```text
?- nth0(1, [a,b,c], X), nth1(1, [a,b,c], Y).
X = b,
Y = a.
?- sum_list([1,2,3], S), max_list([1,5,2], M), min_list([4,2,8], Mi).
S = 6,
M = 5,
Mi = 2.
?- msort([b,a,c,a], L), sort([b,a,c,a], L2), sort(0, @>=, [1,3,2,3], L3).
L = [a, a, b, c],
L2 = [a, b, c],
L3 = [3, 3, 2, 1].
?- findall(P, permutation([1,2,3], P), Ps), length(Ps, N).
Ps = [[1, 2, 3], [1, 3, 2], [2, 1, 3], [2, 3, 1], [3, 1, 2], [3, 2, 1]],
N = 6.
?- flatten([1,[2,[3,4]],5], F).
F = [1, 2, 3, 4, 5].
?- list_to_set([a,b,a], S), subtract([1,2,3],[2],D), union([1,2],[2,3],U), intersection([1,2,3],[2,3,4],I).
S = [a, b],
D = [1, 3],
U = [1, 2, 3],
I = [2, 3].
```

`msort/2` sorts without removing duplicates; `sort/2` removes them; `sort/4` takes a key position (0 means the whole term), an order (`@<`, `@=<`, `@>`, `@>=`) and the list. All sorting uses the **standard order of terms**: variables, then numbers, then atoms, then strings, then compound terms.

If you define your own `append/3` in a program, it replaces the library one. There is one predicate space and the library is not protected, which makes it easy to experiment but means you should not accidentally reuse a library name for something different.

### Higher-order predicates and lambdas

`maplist/2..`, `foldl/4..`, `include/3`, `exclude/3` and `partition/4` take a goal and apply it to list elements. The library includes `yall`-style lambdas: `[X,Y]>>Goal` is an anonymous predicate with parameters `X` and `Y`.

```text
?- maplist([X,Y]>>(Y is X*X), [1,2,3,4], Sq).
Sq = [1, 4, 9, 16].
?- foldl([X,A0,A]>>(A is A0+X), [1,2,3,4], 0, S).
S = 10.
?- exclude([X]>>(0 is X mod 2), [1,2,3,4,5], Odds).
Odds = [1, 3, 5] .
?- maplist(succ, L, [2,3,4]).
L = [1, 2, 3] .
```

The last example is a nice reminder of reversibility: `succ/2` works in both directions, so `maplist(succ, L, [2,3,4])` computes the *predecessors*.

Lambdas make quicksort a four-line program. Add this to `lists.pl`:

```prolog
quicksort([], []).
quicksort([P|Xs], Sorted) :-
    partition([X]>>(X < P), Xs, Smaller, Larger),
    quicksort(Smaller, S1),
    quicksort(Larger, S2),
    append(S1, [P|S2], Sorted).
```

```text
?- quicksort([3,1,4,1,5,9,2,6], S).
S = [1, 1, 2, 3, 4, 5, 6, 9] .
```

Here `partition/4` splits `Xs` into those for which the lambda succeeds and those for which it fails. The lambda refers to the variable `P`, which is not one of its parameters but is already bound by the time the lambda is called, so the lambda sees its value. (The same works for a variable bound earlier in a query: `N = 3, maplist([X,Y]>>(Y is X*N), [1,2], L)` gives `L = [3, 6]`.) Do not rely on a lambda to *bind* such an outside variable; the lambda is copied before it is called, so an unbound outside variable stays unbound.

## Cut, negation and if-then-else

So far every predicate has been a pure relation. Real programs need to say "and stop looking for alternatives". That is the job of the **cut**, written `!`. When the engine executes a cut, it discards every choicepoint made since the predicate was entered: the other clauses of the predicate and any alternatives of goals before the cut. Add these to `lists.pl`:

```prolog
classify(N, negative) :- N < 0, !.
classify(0, zero) :- !.
classify(_, positive).

max_of([X], X).
max_of([H|T], M) :- max_of(T, M0), ( H > M0 -> M = H ; M = M0 ).

insert_sorted(X, [], [X]).
insert_sorted(X, [Y|Ys], [X,Y|Ys]) :- X =< Y, !.
insert_sorted(X, [Y|Ys], [Y|Zs]) :- insert_sorted(X, Ys, Zs).
```

```text
?- classify(-5, C), classify(0, D), classify(7, E).
C = negative,
D = zero,
E = positive.
?- max_of([3,9,2,7], M).
M = 9 .
?- foldl(insert_sorted, [3,1,2], [], S).
S = [1, 2, 3] .
```

In `classify/2` the cut commits to the first clause whose guard succeeds. Without the cuts, `classify(-5, C)` would answer `negative` and then, on backtracking, `positive` as well, because the last clause matches anything.

`( Condition -> Then ; Else )` is the if-then-else construct, and for most situations it is clearer than a cut. If `Condition` succeeds the engine commits to its *first* solution and runs `Then`; otherwise it runs `Else`. There is also the soft-cut `( C *-> T ; E )`, which keeps all solutions of `C` and falls to `E` only if `C` has none.

**Negation as failure**, `\+ Goal`, succeeds when `Goal` has no solution. It is *not* logical negation: it means "I cannot prove it". The practical rule is that `\+` should be called with its variables already bound (or deliberately anonymous), because it never binds anything:

```text
?- \+ parent(ann, _).
true.
```

A cut inside `\+`, `call/1`, the condition of `->` or `findall/3` is local to that construct and cannot cut the surrounding clause. A cut in a clause body cuts the clause.

> **Gotcha** Do not use a cut to make a wrong predicate give the right *first* answer if you also intend to call it in other modes. A cut can make a predicate correct in one direction and silently wrong in another. When you can, write the condition explicitly and keep the predicate logically sound; use cut for efficiency or to commit, not to correct.

## Arithmetic

Prolog arithmetic is explicit: `X = 1 + 2` does *not* compute anything, it unifies `X` with the term `1+2`. To evaluate, use `is/2`; to compare numerically, use `=:=`, `=\=`, `<`, `>`, `=<`, `>=`, which evaluate both sides.

```text
?- X is 7/2, Y is 6/3, Z is 2 ** -1.
X = 3.5,
Y = 2,
Z = 0.5.
?- X is max(3, 4.0), Y is truncate(3.7), Z is 7 mod -2, W is -7 // 2, V is cot(1.0).
X = 4.0,
Y = 3,
Z = -1,
W = -3,
V = 0.6420926159343306.
?- X is gcd(12, 18), Y is msb(1000), Z is 7 rem 3, W is -7 div 2.
X = 6,
Y = 9,
Z = 1,
W = -4.
```

Three details are worth remembering. `/` is exact-or-float: `6/3` is the integer 2, `7/2` is the float 3.5. `//` truncates toward zero (`-7 // 2` is `-3`) while `div` floors (`-7 div 2` is `-4`). And the exponent operators differ on negatives: `2 ** -1` is 0.5, while `2 ^ -1` is a type error because `^` keeps integers integral:

```text
?- X is 2 ^ -1.
ERROR: (is)/2: Type error: `float' expected, found `2' (an integer)
```

Because integers are unbounded, you can compute exactly with big numbers. A memoised Fibonacci, which also introduces the dynamic database, goes far past machine integers:

```prolog
:- dynamic memo_fib/2.

fib(N, F) :- memo_fib(N, F), !.
fib(N, F) :- N < 2, !, F = N.
fib(N, F) :-
    N1 is N - 1, N2 is N - 2,
    fib(N1, F1), fib(N2, F2),
    F is F1 + F2,
    assertz(memo_fib(N, F)).
```

```text
?- fib(100, F).
F = 354224848179261915075.
?- aggregate_all(count, memo_fib(_, _), C).
C = 99.
?- fib(300, F).
F = 222232244629420445529739893461909967206666939096499764990979600.
```

The first clause is the cache lookup, the cut stops the other clauses, and the last clause stores each result with `assertz/1`. Without the cache, `fib(100, F)` would not finish in your lifetime.

## Atoms, strings and formatted output

Prolog has two text types that you will use constantly. An **atom** is a name (`hello`, `'Hello world'`); a **string** is text in double quotes (`"Hello world"`), which in NeoGenera is a Lisp string. A lot of the built-ins convert between them and lists of character codes or characters:

```text
?- atom_codes(abc, Cs), atom_chars(abc, Chs), atom_length(abc, N).
Cs = [97, 98, 99],
Chs = [a, b, c],
N = 3.
?- atom_concat(hello, ' world', A), upcase_atom(A, U).
A = 'hello world',
U = 'HELLO WORLD'.
?- atomic_list_concat([a,b,c], '-', A), atomic_list_concat(Parts, ',', 'x,y,z').
A = 'a-b-c',
Parts = [x, y, z].
?- split_string("a b  c", " ", "", P).
P = ["a", "b", "", "c"].
?- sub_atom(hello, 1, 3, A, S).
A = 1,
S = ell .
?- findall(B-A, atom_concat(B, A, ab), L).
L = [''-ab, a-b, ab-''].
?- atom_number('42', N), atom_number(A, 7).
N = 42,
A = '7'.
```

`atomic_list_concat/3` works as both a joiner and, when its list is unbound, a splitter. `atom_concat/3` with both parts unbound enumerates every way to split the atom. `split_string/4` takes the separator characters and the characters to strip from each piece (note the empty string produced by two adjacent spaces).

The string predicates parallel the atom ones:

```text
?- X = "a string", string_concat(X, " more", Y), string_length(Y, L).
X = "a string",
Y = "a string more",
L = 13.
?- string_code(1, "abc", C), sub_string("hello world", 6, 5, _, S).
C = 97,
S = "world" .
```

> **Gotcha** By default a double-quoted `"text"` is a *string*. `set_prolog_flag(double_quotes, codes)` makes it a list of character codes, which is what ISO Prolog does, and what older textbooks assume. The flag changes how text is *read*, so it does not affect the query in which you set it; it applies from the next clause or query onwards. In the grammar rules later in this chapter a string in a rule body is read as a code list regardless, which is the convenient thing for parsing.

```text
?- set_prolog_flag(double_quotes, codes), X = "ab".
X = "ab".
?- X = "ab".
X = [97, 98].
```

(`:Reset Prolog` puts the flag back.)

### format/2

`format/2` is the workhorse for output. The directives you will use most are `~w` (write), `~q` (write quoted, so it could be read back), `~a` (an atom), `~d` (an integer; `~D` adds thousands separators), `~Nf` (a float with N decimals), `~e`, `~s` (a code list as text), `~p` (print), `~n` (newline), `~c` (a character code; `~*c` takes the repeat count from the argument list), and `~r`/`~R` (radix with a numeric argument, such as `~8r`).

```text
?- format("~w and ~q and ~a~n", [foo('A b'), 'A b', 'A b']).
foo(A b) and 'A b' and A b
true.
?- format("~d ~D ~2f ~e ~s~n", [42, 1234567, 3.14159, 2.5, [104,105]]).
42 1,234,567 3.14 2.500000e+00 hi
true.
?- format("~*c~n", [5, 0'*]).
*****
true.
?- format("~8r ~16r ~8R~n", [64, 255, 64]).
100 ff 100
true.
```

Column handling is where `format` earns its keep. `~t` marks fill positions, `~N|` is a column stop at column N, and `~N+` is a column stop N columns after the previous one. A `~t` before the text right-aligns it; after, left-aligns:

```text
?- format("~w~t~10|~w~n", [name, value]).
name      value
true.
?- format("~t~w~10|~w~n", [right, next]).
     rightnext
true.
?- format("~a~t~15|~a~t~10+~a~n", [name, qty, price]).
name           qty       price
true.
```

To capture output as text instead of printing it, use `format(atom(A), ...)` (or `string(S)`, `codes(C)`) and `with_output_to/2`:

```text
?- format(atom(A), "~w-~w", [a, b]).
A = 'a-b'.
?- with_output_to(string(S), (write(a), write(1))).
S = "a1".
```

Putting columns together gives you a report in a few lines. Here is a multiplication table:

```text
?- forall(between(1, 3, I), (forall(between(1, 5, J), (P is I*J, format("~t~w~4|", [P]))), nl)).
   1   2   3   4   5
   2   4   6   8  10
   3   6   9  12  15
true.
```

The `~t~w~4|` pairs a right-aligning fill with a column stop, so each cell is right-aligned in a four-column field.

`write/1`, `writeq/1`, `print/1` and `write_canonical/1` print terms in progressively more explicit ways. `writeq` quotes whatever needs quoting, and prints operators sensibly:

```text
?- writeq(f(-1, - 1, 1-2, a=b, [a|b], 'X', {a,b}, -(-(1)), 1 - -1)).
f(-1,- 1,1-2,a=b,[a|b],'X',{a,b},- - 1,1- -1)true.
```

(The `true.` follows directly because `writeq` prints no newline. The writer guarantees that what it prints with `writeq` can be read back as the same term, so `- 1` and `-1` are kept distinct.)

## The dynamic database

A Prolog program is a database of clauses, and a running program can change it. `assertz/1` adds a clause at the end of a predicate, `asserta/1` at the front, `retract/1` removes the first clause that unifies, `retractall/1` removes every clause whose head unifies, and `abolish/1` removes the predicate altogether. Predicates that your program will modify should be declared `:- dynamic name/arity.`, which makes them exist (with zero clauses) even before the first assert, so that calling them fails instead of raising an existence error.

A small file that exercises all of these:

```prolog
% db.pl
:- dynamic counter/1, n/1.

counter(0).

next_id(Id) :-
    retract(counter(N)),
    Id is N + 1,
    assertz(counter(Id)).

n(1).
n(2).

grow :- n(X), Y is X + 10, assertz(n(Y)), fail.
grow.
```

```text
?- next_id(A), next_id(B), next_id(C).
A = 1,
B = 2,
C = 3.
?- counter(X).
X = 3.
?- grow.
true.
?- findall(X, n(X), L).
L = [1, 2, 11, 12].
?- asserta(n(0)), assertz(n(9)), findall(X, n(X), L).
L = [0, 1, 2, 11, 12, 9].
?- clause(next_id(X), Body).
Body = (retract(counter(_G1)), _G2 is _G1+1, assertz(counter(_G2))).
?- predicate_property(counter(_), dynamic).
true .
```

Look at `grow/0`. It iterates over `n/1` and *asserts into* `n/1` while doing so. In many systems this would loop forever, since each new clause is also found by the iteration. Here the database follows the **logical update view**: a call sees the clauses that existed when the call started, so `grow` visits `n(1)` and `n(2)` only, and adds `n(11)` and `n(12)`. The loop pattern `generate, act, fail` followed by a second clause that succeeds is the standard way to run side effects over all solutions.

> **Gotcha** In the version of the system this book describes, retracting the *first* clause of a predicate that has two or more clauses and then calling `assertz/1` on the same predicate can lose the new clause. The counter above is safe because `counter/1` only ever holds one clause; `retractall/1` followed by fresh asserts is also safe (the whole predicate is emptied first). If you keep several facts in a dynamic predicate and update them in place, check your results with `listing/1` while you develop, or keep the state in a single clause (a list or an association list) as the counter does. This is a defect, not a design decision, and it may have been corrected in your build.

`listing/1` shows what is in the database, in the same layout it prints for rules, with a `:- dynamic` header for dynamic predicates:

```text
?- listing(counter/1).
:- dynamic counter/1.

counter(3).

true.
```

Because predicates are data, you can build clauses at run time, which is how you create rules from user input or from a table:

```text
?- assertz((double(X, Y) :- Y is X * 2)), double(4, Z).
Z = 8.
```

Note the double parentheses: the argument of `assertz/1` is a single term, the clause `Head :- Body`, and the priority of `:-` is higher than an argument is allowed to have without brackets.

## Errors and exceptions

Prolog errors are terms, thrown with `throw/1` and caught with `catch(Goal, Catcher, Recovery)`. System errors are `error(Formal, Context)`, where `Formal` is one of a small set of shapes:

```text
?- catch(X is foo + 1, error(E, _), true).
E = type_error(evaluable, foo/0).
?- catch(atom_length(_, _), error(E, _), true).
E = instantiation_error.
?- catch(undefined_thing, error(E, _), true).
E = existence_error(procedure, undefined_thing/0).
?- catch(X is 1/0, error(evaluation_error(E), _), true).
E = zero_divisor.
?- catch(atom_length(abc, foo), error(E, _), true).
E = type_error(integer, foo).
```

You can throw anything. A convention that works well is to throw terms of your own shape, and catch them by shape:

```text
?- catch(throw(my_error(42)), my_error(N), (write(caught(N)), nl)).
caught(42)
N = 42.
```

An uncaught error at the top level prints as a message (`ERROR: Unknown procedure: foo/1`) and the query is abandoned; you are back at `?-`.

Calling an undefined predicate is an error rather than a silent failure, unless you set `set_prolog_flag(unknown, fail)`. This is the right default: a misspelled predicate name should not make a query quietly fail. If a predicate is legitimately empty, declare it dynamic.

The library provides `must_be/2` for validating arguments. It throws the standard error terms for you:

```prolog
check_age(A) :- must_be(nonneg, A).
```

```text
?- catch(check_age(foo), error(E, _), true).
E = type_error(integer, foo).
?- catch(must_be(integer, _), error(E, _), true).
E = instantiation_error.
```

A runnable pattern: wrap a risky evaluation and turn the exception into a value.

```prolog
safe_div(X, Y, Z) :-
    catch(Z is X / Y, error(evaluation_error(zero_divisor), _), Z = undefined).
```

```text
?- safe_div(1, 0, Z).
Z = undefined.
?- safe_div(6, 4, Z).
Z = 1.5.
```

Finally, a Lisp error that occurs inside a built-in (or in a Lisp function you call from Prolog) arrives as `error(system_error(Message), _)`, so you can catch it the same way. We will use that in the Lisp bridge section.

## Solving puzzles

Prolog's search is built in, so a puzzle solver is mostly a statement of the rules. We will do three, increasing in difficulty.

### Towers of Hanoi

A recursive solution that prints its moves:

```prolog
hanoi(0, _, _, _) :- !.
hanoi(N, From, To, Via) :-
    N1 is N - 1,
    hanoi(N1, From, Via, To),
    format("move disk ~w from ~w to ~w~n", [N, From, To]),
    hanoi(N1, Via, To, From).
```

```text
?- hanoi(3, left, right, middle).
move disk 1 from left to right
move disk 2 from left to middle
move disk 1 from right to middle
move disk 3 from left to right
move disk 1 from middle to left
move disk 2 from middle to right
move disk 1 from left to right
true.
```

### The wolf, the goat and the cabbage

This is the classic state-space search. A state is a term `s(Farmer, Wolf, Goat, Cabbage)`, each argument being `w` or `e` for the bank. We describe what a legal move is and what an unsafe state is; Prolog's backtracking does the search.

```prolog
opposite(w, e).
opposite(e, w).

safe(s(F, W, G, C)) :-
    ( G == W -> F == G ; true ),
    ( G == C -> F == G ; true ).

move(s(F, W, G, C), farmer_alone, s(F1, W, G, C)) :- opposite(F, F1).
move(s(F, F, G, C), take_wolf,    s(F1, F1, G, C)) :- opposite(F, F1).
move(s(F, W, F, C), take_goat,    s(F1, W, F1, C)) :- opposite(F, F1).
move(s(F, W, G, F), take_cabbage, s(F1, W, G, F1)) :- opposite(F, F1).

solve(Start, Goal, Moves) :- dfs(Start, Goal, [Start], Moves).

dfs(Goal, Goal, _, []) :- !.
dfs(State, Goal, Visited, [Move|Moves]) :-
    move(State, Move, Next),
    safe(Next),
    \+ memberchk(Next, Visited),
    dfs(Next, Goal, [Next|Visited], Moves).
```

Look at how `move/3` uses repeated variables to express the preconditions. In `move(s(F, F, G, C), take_wolf, ...)` the farmer and the wolf share the variable `F`, so the clause can only fire when they are on the same bank. The visited list prevents going round in circles. Run it:

```text
?- solve(s(w,w,w,w), s(e,e,e,e), Moves).
Moves = [take_goat, farmer_alone, take_wolf, take_goat, take_cabbage, farmer_alone, take_goat] .
```

Seven crossings: the goat first, back alone, the wolf across, the goat back, the cabbage across, back alone, and finally the goat again. The solver is depth-first, so it finds *a* solution, not necessarily a shortest one; here the first one it finds happens to be the minimal seven moves. For guaranteed shortest paths, search breadth-first with a queue (exercise 3).

### SEND + MORE = MONEY

Replace each letter by a distinct digit so that `SEND + MORE = MONEY`. With a constraint solver this is trivial; we do not have one, so we use the technique that does not need one: choose digits with `select/3`, which removes the chosen digit from the pool, guaranteeing the letters are distinct, and reject early.

```prolog
puzzle([S,E,N,D], [M,O,R,E], [M,O,N,E,Y]) :-
    Digits = [0,1,2,3,4,5,6,7,8,9],
    M = 1, select(M, Digits, D0),
    select(S, D0, D1), S >= 8,
    select(O, D1, D2),
    select(E, D2, D3),
    select(N, D3, D4),
    select(D, D4, D5),
    select(R, D5, D6),
    select(Y, D6, _),
    1000*S + 100*E + 10*N + D + 1000*M + 100*O + 10*R + E =:=
        10000*M + 1000*O + 100*N + 10*E + Y.
```

Two pieces of reasoning shortened the search. `M` must be 1, since the sum of two four-digit numbers is under 20000; and so `S + M` (plus a possible carry) must reach 10, which forces `S` to be 8 or 9. Remember to remove `M` from the pool before choosing the other digits: forgetting that (an easy mistake) lets another letter take the digit 1 as well, and the program proudly reports a wrong "solution".

```text
?- puzzle([S,E,N,D],[M,O,R,E],[M,O,N,E,Y]).
S = 9,
E = 5,
N = 6,
D = 7,
M = 1,
O = 0,
R = 8,
Y = 2 .
```

Check: 9567 + 1085 = 10652. On this system the search took about a second. The engine does something like 70,000 logical inferences per second, which is perfectly adequate for puzzles of this size but is a reason to prune early rather than generate everything and test afterwards.

### The bundled puzzles

`examples/prolog/` contains three more worth reading. `queens.pl` places N queens one per column by generate-and-test and counts solutions with `aggregate_all(count, ...)`; `zebra.pl` is Lewis Carroll's zebra puzzle written as thirteen `member/2` constraints over a list of `h(Colour, Nationality, Pet, Drink, Smoke)` terms; `expert.pl` is a small backward-chaining rule base. Load them and try:

```text
?- queens(6, Qs), print_board(Qs).
 . . . . Q .
 . . Q . . .
 Q . . . . .
 . . . . . Q
 . . . Q . .
 . Q . . . .
Qs = [5, 3, 1, 6, 4, 2] .
?- count_solutions(6, N).
N = 4.
?- identify([hair, hooves, black_stripes], A).
A = zebra.
?- zebra(Owner, Water).
Owner = japanese,
Water = norwegian .
```

The zebra puzzle is a good stress test of unification and backtracking, and it also drove the discovery of a subtle engine bug (variables of a clause body must all exist before the first body goal runs, or backtracking into a goal can see a stale binding) that is now covered by a regression test. The expert system works by asserting what has been *observed* as facts, then letting each animal rule (`animal(zebra) :- ungulate, has(black_stripes).`) chain backwards through intermediate concepts such as `ungulate` and `mammal`. It is the whole of the "expert system shell" idea in thirty lines.

## Grammars: definite clause notation

Parsing is where Prolog stops being merely convenient and becomes startlingly good. A **definite clause grammar** (DCG) is a grammar written as Prolog rules with the arrow `-->`, and it compiles into ordinary clauses.

Each nonterminal in a DCG rule describes a stretch of a list: the part of the input it *consumes*. The translation adds two arguments to every nonterminal, the list before and the list after. You can see the translation with `expand_term/2`:

```text
?- expand_term((a --> b, [x], {c}), T).
T = (a(_G1, _G2) :- b(_G1, _G3), _G3=[x|_G4], c, _G4=_G2).
```

`b` consumes from `_G1` leaving `_G3`; the terminal `[x]` consumes `x` from `_G3` leaving `_G4`; the braces `{c}` run the Prolog goal `c` without consuming input; and what is left, `_G4`, is what `a` leaves. A DCG, then, is a *difference list* in disguise, and that is the reason the parsing is efficient: there is no list appending.

The notation in rule bodies:

| Written | Meaning |
|---|---|
| `[a, b]` | Terminals: consume exactly these items |
| `"ab"` | A string terminal, read as the code list `[97, 98]` inside a rule |
| `{Goal}` | Call a Prolog goal, consuming nothing |
| `!` | Cut, as usual |
| `\+ NT` | Look ahead: succeed if `NT` does not match, consuming nothing |
| `( A ; B )`, `( A -> B ; C )`, `A | B` | Alternatives and conditionals |
| `call(G, Args...)` | `call//N`: call `G` with the two extra list arguments |
| `Head, [x] --> Body` | Pushback: after matching, put `x` back on the input |

`phrase/2` runs a grammar on a list, and `phrase/3` also returns what is left over (`phrase(Grammar, List, Rest)`).

### A sentence grammar that builds parse trees

Most of the power comes from giving nonterminals *arguments*. Here the first argument of `noun_phrase` and `verb_phrase` carries grammatical number, so that agreement is enforced by unification, and the last argument builds a parse tree.

```prolog
sentence(s(NP, VP)) --> noun_phrase(Num, NP), verb_phrase(Num, VP).
noun_phrase(Num, np(D, N)) --> det(Num, D), noun(Num, N).
verb_phrase(Num, vp(V, NP)) --> verb(Num, V), noun_phrase(_, NP).
verb_phrase(Num, vp(V)) --> verb(Num, V).

det(_, det(the)) --> [the].
det(sing, det(a)) --> [a].
noun(sing, n(cat)) --> [cat].
noun(sing, n(dog)) --> [dog].
noun(plur, n(cats)) --> [cats].
noun(plur, n(dogs)) --> [dogs].
verb(sing, v(chases)) --> [chases].
verb(sing, v(sleeps)) --> [sleeps].
verb(plur, v(chase)) --> [chase].
verb(plur, v(sleep)) --> [sleep].
```

```text
?- phrase(sentence(T), [the, cat, chases, a, dog]).
T = s(np(det(the), n(cat)), vp(v(chases), np(det(a), n(dog)))) .
?- phrase(sentence(T), [the, cats, chases, the, dog]).
false.
?- phrase(sentence(_), [the, cats, chase, the, dogs]).
true .
?- phrase(sentence(T), [a, cat, sleeps]).
T = s(np(det(a), n(cat)), vp(v(sleeps))) .
```

The second sentence fails because `cats` fixes `Num = plur` and `chases` demands `sing`. Nothing in the grammar *checks* agreement; it simply cannot unify.

Because a grammar is a relation, the same program runs backwards. Leave the sentence unbound and Prolog *generates* sentences:

```text
?- phrase(sentence(_), S).
S = [the, cat, chases, the, cat] ;
S = [the, cat, chases, the, dog] ;
S = [the, cat, chases, the, cats] ;
S = [the, cat, chases, the, dogs] .
?- findall(S, phrase(sentence(_), S), L), length(L, N).
L = [[the, cat, chases, the, cat], [the, cat, chases, the, dog], [the, cat, chases, the, cats], [the, cat, chases, the, dogs], [the, cat, chases, a, cat], [the, cat, chases, a, dog], [the, cat, sleeps, the, cat], [the, cat, sleeps, the, dog], [the, cat, sleeps, the, cats], [the, cat, sleeps, the, dogs], [the, cat, sleeps, a, cat], [the, cat, sleeps, a, dog], ...],
N = 84.
```

(The top level abbreviates long lists with `...` when it prints answers; the list has 84 elements.)

### A calculator with variables

Now a more realistic job: a small language where you can write `x = 3*(4+5)` and then `y = x - 7/2`. A good parser has two stages: a **tokenizer** that turns characters into tokens, and a **parser** that turns tokens into a tree. Both are DCGs, the first reading a list of character codes, the second a list of tokens.

Stage one, characters to tokens:

```prolog
tokens([T|Ts]) --> blanks, token(T), !, tokens(Ts).
tokens([]) --> blanks.

blanks --> [C], { code_type(C, space) }, !, blanks.
blanks --> [].

token(num(N)) --> digit(D), digits(Ds), { number_codes(N, [D|Ds]) }.
token(id(A)) --> [C], { code_type(C, alpha) }, id_rest(Cs), { atom_codes(A, [C|Cs]) }.
token(P) --> [C], { memberchk(C, `+-*/()=`), char_code(P, C) }.

digit(D) --> [D], { code_type(D, digit) }.
digits([D|Ds]) --> digit(D), !, digits(Ds).
digits([]) --> [].
id_rest([C|Cs]) --> [C], { code_type(C, alnum) }, !, id_rest(Cs).
id_rest([]) --> [].
```

The back-quoted text `` `+-*/()=` `` is another way to write a code list (the codes of those characters). `code_type/2` classifies characters: `space`, `digit`, `alpha`, `alnum`. Note the cut after `digit(D)` in `digits//1`: it makes the tokenizer *greedy*, taking as many digits as there are. Without it, `digits` could also give back digits on backtracking and `12` could tokenise as `1` and `2`.

```text
?- string_codes("x1 = 3*(4+5)", Cs), phrase(tokens(T), Cs).
Cs = [120, 49, 32, 61, 32, 51, 42, 40, 52, 43, 53, 41],
T = [id(x1), =, num(3), *, '(', num(4), +, num(5), ')'].
```

Stage two, tokens to a tree. The grammar is the standard layering that gives operators their precedence: an expression is terms joined by `+` and `-`; a term is factors joined by `*` and `/`; a factor is a number, a variable, a negation or a parenthesised expression. The `_tail` rules carry an accumulator so that the operators associate to the left:

```prolog
stmt(assign(V, E)) --> [id(V), =], !, expr(E).
stmt(E) --> expr(E).

expr(E) --> term(T), expr_tail(T, E).
expr_tail(L, E) --> [+], !, term(R), expr_tail(plus(L, R), E).
expr_tail(L, E) --> [-], !, term(R), expr_tail(minus(L, R), E).
expr_tail(E, E) --> [].

term(T) --> factor(F), term_tail(F, T).
term_tail(L, T) --> [*], !, factor(R), term_tail(times(L, R), T).
term_tail(L, T) --> [/], !, factor(R), term_tail(divide(L, R), T).
term_tail(T, T) --> [].

factor(num(N)) --> [num(N)].
factor(var(V)) --> [id(V)].
factor(neg(F)) --> [-], factor(F).
factor(E) --> ['('], expr(E), [')'].
```

```text
?- string_codes("2+3*4-1", Cs), phrase(tokens(T), Cs), phrase(stmt(Tree), T).
Cs = [50, 43, 51, 42, 52, 45, 49],
T = [num(2), +, num(3), *, num(4), -, num(1)],
Tree = minus(plus(num(2), times(num(3), num(4))), num(1)) .
```

The tree shows that `3*4` binds tighter than `+`, and that `2+...-1` associates left. Let us look at what the compiler made of one of the tail rules:

```text
?- listing(expr_tail/4).
expr_tail(A, B, C, D) :-
    C=[+|E],
    !,
    E=F,
    term(G, F, H),
    expr_tail(plus(A, G), B, H, D).
expr_tail(A, B, C, D) :-
    C=[-|E],
    !,
    E=F,
    term(G, F, H),
    expr_tail(minus(A, G), B, H, D).
expr_tail(A, A, B, C) :-
    B=C.
```

It is the rule you wrote, plus two extra arguments (`expr_tail/4`, not `/2`; the two arguments you wrote, plus the pair).

Stage three, evaluation is plain Prolog, not DCG. The tree is evaluated against an environment (a list of `Name-Value` pairs), and unknown variables throw an exception:

```prolog
eval(num(N), _, N).
eval(var(V), Env, X) :- ( memberchk(V-X, Env) -> true ; throw(unbound_variable(V)) ).
eval(neg(E), Env, X) :- eval(E, Env, Y), X is -Y.
eval(plus(A, B), Env, X)   :- eval(A, Env, P), eval(B, Env, Q), X is P + Q.
eval(minus(A, B), Env, X)  :- eval(A, Env, P), eval(B, Env, Q), X is P - Q.
eval(times(A, B), Env, X)  :- eval(A, Env, P), eval(B, Env, Q), X is P * Q.
eval(divide(A, B), Env, X) :- eval(A, Env, P), eval(B, Env, Q), X is P / Q.
```

Finally a driver that keeps the variables in the dynamic database:

```prolog
:- dynamic var_value/2.

run_line(Text) :-
    string_codes(Text, Codes),
    (   phrase(tokens(Toks), Codes), phrase(stmt(Tree), Toks)
    ->  findall(V-X, var_value(V, X), Env),
        execute(Tree, Env)
    ;   format("syntax error in ~q~n", [Text])
    ).

execute(assign(V, E), Env) :- !,
    eval(E, Env, X),
    retractall(var_value(V, _)),
    assertz(var_value(V, X)),
    format("~w = ~w~n", [V, X]).
execute(E, Env) :-
    eval(E, Env, X),
    format("~w~n", [X]).
```

A session:

```text
?- run_line("x = 3*(4+5)").
x = 27
true.
?- run_line("y = x - 7/2").
y = 23.5
true.
?- run_line("x * y + -2").
632.5
true.
?- run_line("2 +").
syntax error in "2 +"
true.
?- catch(run_line("z + 1"), unbound_variable(V), (format("unbound: ~w~n", [V]))).
unbound: z
V = z.
```

Note how the three stages are separate predicates joined by data. You can test the tokenizer, the parser and the evaluator independently; you can replace the parser by one for a different syntax; and you can reuse `eval/3` for trees built in some other way. Using `->` in `run_line/1` (`phrase(...) -> execute ; syntax error`) means that the first complete parse is taken, which is what you want for an unambiguous grammar.

> **Tip** `examples/prolog/expr.pl` is the compact version of the same idea. It parses and evaluates in one pass, putting the arithmetic inside `{ }` blocks in the rules, and `calc("2+3*(4-1)", V)` gives `11`. The one-pass style is shorter; the tree-then-evaluate style used above is easier to extend (to print the tree, optimise it, or compile it).

> **Gotcha** Left recursion is the classic DCG trap. A rule such as `expr(E) --> expr(L), [+], term(R), ...` calls itself before consuming a single token and loops forever. That is why the grammar above uses the `_tail` accumulator pattern to get left associativity without left recursion.

## Watching the machine: the tracer

When a predicate misbehaves, `trace/0` prints what the engine is doing. Every call of a user predicate prints the four ports: **Call** (the goal is entered), **Exit** (it succeeded), **Redo** (backtracking re-entered it for another solution) and **Fail** (no more solutions). Each line carries a call number, and the depth is shown by indentation. Here is `my_append/3` splitting a list, from `lists.pl`:

```text
?- trace, my_append(X, [3], [1,2,3]), notrace.
Call: (1) my_append(_G1, [3], [1, 2, 3])
 Call: (2) my_append(_G2, [3], [2, 3])
  Call: (3) my_append(_G3, [3], [3])
  Exit: (3) my_append([], [3], [3])
 Exit: (2) my_append([2], [3], [2, 3])
Exit: (1) my_append([1, 2], [3], [1, 2, 3])
X = [1, 2] .
```

You can read the recursion straight off the indentation, and the unbound variables (`_G1`, `_G2`, ...) filling in as the exits come back.

Tracing every call is too much for real programs, so `spy(Name/Arity)` traces only that predicate. `nospy/1` and `nospyall/0` remove spy points, and `tracing/0` tests whether tracing is on:

```text
?- spy(ancestor/2), ancestor(bob, jim), nospyall.
Call: (1) ancestor(bob, jim)
 Call: (2) ancestor(ann, jim)
 Fail: (2) ancestor(ann, jim)
  Call: (3) ancestor(pat, jim)
  Exit: (3) ancestor(pat, jim)
Exit: (1) ancestor(bob, jim)
true .
```

The Fail line (2) tells you something: the engine tried `ancestor(ann, jim)`, found no solution (ann has no children), and went back to try the other child of bob. This is exactly the sort of fact that is hard to see from the program text.

The Listener commands `:Trace Prolog on` and `:Trace Prolog off` do the same for a whole session, and in the editor `C-c C-t` toggles tracing.

> **Note** The tracer *prints and continues*. It never stops to ask you what to do, unlike the classic four-port debugger. Use the Listener's scrollback to read the output. Its output goes to the Listener, not through `with_output_to/2`, so you cannot capture a trace into a string.

## PROLOG mode in the editor

Open any file ending in `.pl`, `.pro` or `.prolog` (or use `M-x prolog mode`) and the editor switches to PROLOG mode. It colours comments, quoted text, variables, the names of clause heads, built-in predicates and the neck `:-`, and it knows where each clause starts and ends (using the real Prolog reader, so a `.` inside quotes or a comment does not confuse it).

| Keys | Does |
|---|---|
| `TAB` | Indents the line: heads at the margin, body goals four columns in, `( If -> Then ; Else )` blocks laid out, arguments aligned after an open parenthesis |
| `C-j` | Ends the line and indents the next |
| `C-M-a`, `C-M-e` | Start and end of the clause |
| `C-M-f`, `C-M-b` | Next and previous clause |
| `C-M-h` | Marks the clause |
| `C-c C-c` | Compiles the region, or else the whole predicate at point (all its consecutive clauses) |
| `C-c C-b` | Compiles the buffer |
| `C-c C-q` | Asks for a query, runs it, and shows the answers in `*Prolog Output*` |
| `C-c C-e` | Runs the goal on the current line (the text after `?-` if there is one) |
| `C-c C-l` | Lists the clauses of the predicate named at point |
| `C-c C-t` | Toggles tracing |
| `C-c C-w` | Visits the compiler warnings one by one (`C-.` goes on) |
| `M-.` | Edits the definition of the predicate named at point (in this buffer, else in the file it was consulted from) |

The workflow that suits Prolog best is *incremental*: put a few clauses in the buffer, compile the predicate you are working on with `C-c C-c`, then test it without leaving the editor. For a one-off question press `C-c C-q`, type the goal at the prompt, and read the answers in `*Prolog Output*`. To keep a favourite test next to the code, write the goal on a line of its own, for instance

```prolog
?- grandparent(tom, W).
```

and press `C-c C-e` on that line to run it. The command takes the text after `?-` if the line has one, and otherwise the whole line.

The important property is what compilation *replaces*. When you compile a region, only the predicates that appear in the region are replaced, and what replaces them is the clauses in the region, so: edit `grandparent/2`, press `C-c C-c` inside it, and the rest of the program, including data you have asserted, is left alone. The system tracks, per predicate, which source (file or buffer) defined it. The first clause of a predicate that comes from the same source wipes the earlier definition from that source. That is also why consulting a file twice gives you the second version rather than two copies of every clause.

The usual change-tracking commands work on predicates the way the Lisp ones work on functions: `M-x list definitions` lists the predicates of the buffer, and `M-x edit changed definitions of buffer`, `list changed definitions` and `compile changed definitions of buffer` show or recompile what changed since the buffer was last compiled (with a numeric argument of 1, since the file was read; with 2, since it was saved).

### Warnings

Loading a file gathers two kinds of warning, which you can see in the Listener right after loading, in `:Show Prolog Warnings`, and in the editor with `C-c C-w`. The most useful is the **singleton variable** warning: a variable named once in a clause is almost always a typo.

```prolog
bad(X, Y) :- foo(X).
```

```text
Warning: db.pl:26:
Warning:    Singleton variables: [Y]
```

If you really do not care about the argument, write `_Y` or `_`. The other warning is a *directive that failed or raised an error*. Syntax errors in a clause are reported with the line and column, the clause is skipped, and reading goes on with the next clause, so one typo does not stop the file loading.

Loading text with a singleton, a failing directive and a broken clause produces these lines (the file name here is the generic "Prolog text" because the clauses came from a string):

```text
Warning: Prolog text:1:
Warning:    Singleton variables: [Y]
Warning: Prolog text:3:
Warning:    Goal (directive) failed: user:fail
ERROR: Prolog text:4:2:
ERROR:    Syntax error: Unexpected end of clause (line 4, column 2)
```

The hook `term_expansion/2` lets a program rewrite clauses as they are read. Declare it `dynamic` and define it; the result, a term or a list of terms, replaces the original. This is a compact way to define a declarative layer, for example making every `color(X)` fact also an English-spelled `colour(X)`:

```prolog
:- dynamic term_expansion/2.
term_expansion(color(X), [color(X), colour(X)]).
color(red).
color(green).
```

```text
?- findall(C, colour(C), L).
L = [red, green].
```

And `:- initialization(Goal).` runs a goal once the whole file has been loaded, which is the usual place to put a `main`.

## Prolog and Lisp together

Everything so far could have been done in any Prolog. This section is about what only this one can do: Prolog and Lisp in one image, one data representation, one database.

### Calling Prolog from Lisp

The `PROLOG` package is the interface. A *goal* is a string of Prolog text, or a Prolog term. The functions you will use most:

| Function | Result |
|---|---|
| `(prolog:consult "file.pl")` | Loads a file; returns the number of clauses and a list of warnings |
| `(prolog:consult-string text)` | The same for a string |
| `(prolog:query goal &key limit raw)` | A list with one element per solution: an alist of `(variable-name . value)`, values converted to Lisp. A query without variables that succeeds gives `(NIL)`; one that fails gives `NIL` |
| `(prolog:prove goal)` | True if the goal has a solution |
| `(prolog:do-query (bindings goal) body...)` | Runs the body for each solution |
| `(prolog:assert "likes(mary, wine)")` | Adds a clause |
| `(prolog:define-predicate "name" arity function)` | Defines a Prolog predicate in Lisp: the function gets the argument terms and returns true or false |
| `(prolog:define-solutions "name" arity function)` | Defines a non-deterministic predicate in Lisp |
| `(prolog:parse "foo(X)")`, `(prolog:term-string term)` | Text to term and back |
| `(prolog:from-lisp x)`, `(prolog:to-lisp term)` | Convert values |
| `(prolog:unify a b)`, `(prolog:deref term)` | Work on terms directly |
| `(prolog:reset)` | Removes the user's predicates, operators and flags |
| `(prolog:toplevel)` | Runs the interactive top level |

Start with the basics, using the family tree:

```lisp
(prolog:consult "family.pl")
(prolog:query "parent(tom, X)")
```

```text
((("X" . BOB)) (("X" . LIZ)))
```

There is one element per solution, and each element is an alist from variable *names* (strings) to values. The values are converted. Atoms become Lisp symbols (with upper-case names, in the current package), lists become Lisp lists, and strings and numbers stay themselves:

```text
(prolog:query "parent(tom, X)" :limit 1)          =>  ((("X" . BOB)))
(prolog:query "parent(zed, X)")                   =>  NIL
(prolog:query "parent(tom, bob)")                 =>  (NIL)
(prolog:prove "parent(tom, bob)")                 =>  T
(prolog:prove "parent(bob, tom)")                 =>  NIL
(prolog:query "descendants(tom, Ds)")             =>  ((("Ds" BOB LIZ ANN PAT JIM)))
(prolog:query "X = f(a, [1,2], \"s\", 2.5, Y)")   =>  ((("X" F A (1 2) "s" 2.5 :_G1) ("Y" . :_G1)))
```

Pay attention to the second and third lines. *No solutions* is `NIL`; *one solution with no variables to report* is `(NIL)`, a list containing one empty alist. Use `prolog:prove` when you only want a yes or no. In the last line a compound term `f(a, ...)` became the list `(F A (1 2) "s" 2.5 :_G1)`: the functor first, then the arguments. An unbound variable in a result appears as a keyword such as `:_G1`, and the same variable gets the same keyword wherever it occurs. If you want to look at terms as Prolog terms rather than converting them, pass `:raw t`.

The conversion rules in the other direction (from Lisp into Prolog) are: integers, floats and strings are themselves; a Lisp list is a Prolog list and `NIL` is `[]`; `T` is `true`; any other symbol is the atom with its lower-case name; and an object of any other kind (a structure, a stream) passes through as an opaque value that Prolog can hold and hand back but not take apart. You can see the conversions directly:

```lisp
(prolog:from-lisp '(1 2 foo "x" t nil))      ; prints as [1,2,foo,"x",true,[]]
(prolog:to-lisp (prolog:parse "f(a, [b, c], g(h))"))   ; => (F A (B C) (G H))
```

`prolog:do-query` runs a body once per solution, which is the idiomatic way to turn answers into Lisp-side action:

```lisp
(prolog:do-query (b "grandparent(G, C)")
  (format t "~A -> ~A~%" (cdr (assoc "G" b :test #'string=)) (cdr (assoc "C" b :test #'string=))))
```

```text
TOM -> ANN
TOM -> PAT
BOB -> JIM
```

Prolog errors that are not caught inside Prolog reach Lisp as a condition of type `pl-error` (a subtype of `error`), so `handler-case` works, with the message that the top level would have printed:

```lisp
(handler-case (prolog:query "nosuch(1)")
  (error (e) (format t "~S: ~A~%" (type-of e) e)))
```

```text
PL-ERROR: Unknown procedure: nosuch/1
```

### A worked example: a flight planner

Here is a program whose *data* lives in Lisp and whose *reasoning* lives in Prolog. The flights are a Lisp list; the route search is Prolog; the result comes back as a Lisp list. The file is `bridge.lisp`:

```lisp
;;; Lisp data becomes Prolog facts; Prolog answers come back as Lisp lists.
(defparameter *flights*
  '((london paris 1) (paris rome 2) (rome athens 3) (london madrid 2) (madrid rome 3) (paris berlin 2)))

(prolog:reset)
(prolog:consult-string "
route(A, B, [A,B], C) :- flight(A, B, C).
route(A, B, [A|Path], Cost) :-
    flight(A, X, C1),
    route(X, B, Path, C2),
    Cost is C1 + C2.
cheapest(A, B, Path, Cost) :-
    findall(C-P, route(A, B, P, C), Routes),
    keysort(Routes, [Cost-Path|_]).
")
(dolist (f *flights*)
  (prolog:assert (format nil "flight(~(~A~), ~(~A~), ~D)" (first f) (second f) (third f))))

(defun cheapest-route (from to)
  (let ((r (car (prolog:query (format nil "cheapest(~(~A~), ~(~A~), P, C)" from to)))))
    (when r (values (cdr (assoc "P" r :test #'string=)) (cdr (assoc "C" r :test #'string=))))))

(print (multiple-value-list (cheapest-route 'london 'athens)))
(print (cheapest-route 'athens 'london))
(print (cdr (assoc "Bs" (car (prolog:query "findall(B, flight(london, B, _), Bs)")) :test #'string=)))
```

```text
((LONDON PARIS ROME ATHENS) 6)
NIL
(PARIS MADRID)
```

The cheapest way from London to Athens is London, Paris, Rome, Athens for a cost of 6 (the alternative through Madrid costs 8); Athens to London is impossible because the flights are one-way; and the last line fetches one list-valued variable out of an answer. The `~(~A~)` in the `format` directive lower-cases the symbol name, because Prolog atoms are case-sensitive and the Lisp reader upcases symbols. Mixing up the case is the most common mistake in this interface; if a query that should succeed fails, print the goal string you built.

> **Note** `prolog:reset` at the top removes the user's predicates, operators and flags (the library stays), which makes a script repeatable. The same operation is `:Reset Prolog` at the Listener.

### Predicates written in Lisp

`prolog:define-predicate` makes a Lisp function into a Prolog predicate. The function receives one argument per Prolog argument, as Prolog *terms* (possibly unbound variables) not converted values, and it returns true or false. To read an input argument use `prolog:deref`; to bind an output argument use `prolog:unify`, which also gives you the success flag:

```lisp
(prolog:define-predicate "shout" 2
  (lambda (in out)
    (let ((s (prolog:deref in)))
      (and (stringp s) (prolog:unify out (string-upcase s))))))
(prolog:consult-string "greet(Name, Msg) :- format(string(S), \"hello, ~w\", [Name]), shout(S, Msg).")
(prolog:query "greet(world, M)")
```

```text
((("M" . "HELLO, WORLD")))
```

The check `(stringp s)` is how the predicate says "I only work when the first argument is bound to a string". A predicate written in Lisp is not reversible unless you make it so; it runs once and either unifies or fails.

For a predicate with several solutions, use `prolog:define-solutions`: the function returns a *list of solutions*, each a list of values to unify with the arguments, in order. Prolog backtracks over them:

```lisp
(prolog:define-solutions "prime_below" 2
  (lambda (limit p)
    (declare (ignore p))
    (let ((n (prolog:deref limit)))
      (loop for i from 2 below n
            when (loop for d from 2 to (isqrt i) never (zerop (mod i d)))
              collect (list n i)))))
```

```text
?- prime_below(20, P).
P = 2 ;
P = 3 ;
P = 5 ;
P = 7 ;
P = 11 ;
P = 13 ;
P = 17 ;
P = 19.
?- prime_below(30, P), P > 20.
P = 23 ;
P = 29.
?- findall(P, prime_below(30, P), Ps), sum_list(Ps, S).
Ps = [2, 3, 5, 7, 11, 13, 17, 19, 23, 29],
S = 129.
```

(The transcript is the real answer set; the Lisp-side output from `prolog:query` was the same list of bindings in alist form.) Because the Lisp function simply returns *all* the solutions up front, this is the right tool for finite tables, not for infinite generators.

Since a Prolog opaque value can be any Lisp object, you can pass structures through:

```lisp
(defstruct pt x y)
(prolog:define-predicate "make_pt" 3
  (lambda (x y p) (prolog:unify p (make-pt :x (prolog:deref x) :y (prolog:deref y)))))
```

```text
?- make_pt(1, 2, P), lisp_call('pt-x', [P], X).
P = <#S(PT :X 1 :Y 2)>,
X = 1.
```

### Calling Lisp from Prolog

Three predicates go the other way:

| Predicate | Does |
|---|---|
| `lisp(Form)` | Evaluates the Lisp form written in the atom or string `Form`; succeeds unless the value is `NIL` |
| `lisp(Result, Form)` | Evaluates the form and unifies `Result` with its value, converted to Prolog |
| `lisp_call(Name, Args, Result)` | Calls the Lisp function `Name` with the arguments (converted to Lisp) and unifies `Result` |

```text
?- lisp(X, '(+ 1 2 3)').
X = 6.
?- lisp(X, '(expt 2 100)').
X = 1267650600228229401496703205376.
?- lisp(X, '(mapcar (lambda (x) (* x x)) (list 1 2 3))').
X = [1, 4, 9].
?- lisp(X, '(sqrt 2)'), Y is X * 2.
X = 1.4142135623730951,
Y = 2.8284271247461903.
?- lisp_call(reverse, [[a, b, c]], R).
R = [c, b, a].
?- lisp_call(string_upcase, ["abc"], R).
R = "ABC".
```

The form is read in the `CL-USER` package. Write it as a quoted atom, with the Lisp parentheses inside the quotes, since Prolog would otherwise try to parse them. Two things to remember about `lisp/1`: it *succeeds unless the value is `NIL`*, so a form for its side effect that happens to return `NIL` makes the goal fail, and a function name that contains a hyphen must be quoted (`lisp_call('pt-x', ...)`), because unquoted `pt-x` is the Prolog term `pt - x`:

```text
?- lisp('(format t "hi from lisp~%")').
hi from lisp
false.
```

The text printed, but `format` returned `NIL`, so the goal failed. If you want to call something for effect, end the form with a non-nil value, as in `'(progn (format t "hi~%") t)'`.

Errors inside Lisp become Prolog exceptions of the form `error(system_error(Message), _)`:

```text
?- catch(lisp(X, '(error "boom")'), error(E, _), true).
E = system_error("boom").
?- catch(lisp(X, '(car 5)'), error(E, _), true).
E = system_error("The value 5 is not of type LIST").
```

> **Tip** A Prolog program that depends on Lisp functions gets the whole system for free. The bundled `dna.pl` translates DNA with a grammar and uses the bioinformatics function `reverse_complement` from Prolog (`lisp_call(reverse_complement, [Dna], Reverse)`). The `translate/2` there reads the DNA as a list of bases, runs a DCG that groups bases into codons, looks each codon up in the genetic code, and stops at the first stop codon. `translate("ATGGCCATTGTAATGGGCCGCTGA", P)` gives `MAIVMGR`. The grammar is Prolog; the string handling and the complement logic are Lisp; neither side had to be rewritten to suit the other.

Here is the whole bundled demo run from Lisp, `examples/16-prolog.lisp`. The last lines of its output are:

```text
Eight queens: 92 solutions, the first (4 2 7 3 6 8 5 1)
A tawny animal with dark spots that eats meat and has hair is a CHEETAH
2+3*(4-1) = 11, and 7/2 = 3.5
ATGGCCATTGTAATGGGCCGCTGA translates to MAIVMGR
Its other strand reads TACAATGGCCAT
From Prolog: lisp/2 says 1267650600228229401496703205376
A predicate written in Lisp: 12 squared is 144
2 ** 200 = 1606938044258990275541962092341162602522202993782792835301376
The zebra belongs to the japanese and the norwegian drinks water
```

## Practical notes

**Consulting.** `consult/1` (also `[file]`, `ensure_loaded/1`, `:Consult Prolog`) reads a file clause by clause. A clause is added to the database; a directive `:- Goal.` is run. Consulting a file again *replaces* the predicates it defines. Relative file names are looked for next to the file being consulted, and `.pl`, `.pro` and `.prolog` may be left out. A file can also be part of a system definition (`defsystem`, `load-system`, `compile-system` accept `.pl` files), and `prolog:compile-file` writes a compiled-code file that consults the program when loaded.

**Operators.** `op/3` defines your own operators, and a directive is the right place for it, since a new operator cannot be used in the same query that defines it:

```prolog
:- op(700, xfx, ===>).
:- op(200, xfy, and).
rule(a and b ===> c).
```

`current_op/3` enumerates what exists. Operators are just syntax for terms; `a and b ===> c` is the term `===>(and(a,b), c)`.

**Memory and recursion.** Deep recursion is cheap, because the engine keeps its continuations and choicepoints on the heap and not on the Lisp stack. Taking the length of a list of 100,000 elements with the naive non-tail-recursive `len/2` is fine:

```text
?- numlist(1, 100000, L), len(L, N).
L = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, ...],
N = 100000.
```

The Tool Kit also guards against runaway programs. A computation that grows past the flag `stack_limit` (128 MB by default, changed with `set_prolog_flag(stack_limit, Bytes)`) is meant to stop with `resource_error(memory)`, which `catch/3` can handle. The engine cannot recover from a true heap exhaustion, so this guard is what stands between a typo and a dead image. Do not experiment with infinite recursion on a world you care about before saving it. Single allocations such as `length/2` and `numlist/3` with a huge count are capped at a million elements.

There is no occurs check in unification: `X = f(X)` quietly makes a cyclic term, and the top level prints it truncated:

```text
?- X = f(X).
X = f(f(f(f(f(f(f(f(f(f(f(f(f(...))))))))))))).
```

Use `unify_with_occurs_check/2` where you need soundness.

**Speed.** The engine runs about 70,000 logical inferences per second. It is an interpreter written in Lisp, designed for programs of the size this Tool Kit is meant for: grammars, rule bases, puzzle solvers and symbolic work on small data. For a heavy numeric loop, write the loop in Lisp and call it with `lisp_call/3`.

**What is missing.** No modules (a `Module:Goal` prefix is accepted and ignored); no tabling (`:- table` is accepted and ignored, so left-recursive programs that rely on it still loop); no coroutining (`dif/2` is only `\==`, and there is no `freeze/2`); no attributed variables or constraint libraries; no dicts; no threads; and only a small subset of the stream layer. `setup_call_cleanup/3` runs its goal as `once`. If a program you port depends on CLP(FD), the usual replacement is `select/3`-based search with early pruning, as in the SEND+MORE example.

## Exercises

1. **Aunts and cousins.** Using `family.pl`, define `aunt_or_uncle(X, Y)` (a sibling of a parent of `Y`) and `cousin(X, Y)` (their parents are siblings). Test them with new facts you add to the file. Then define `related(X, Y)` as "have a common ancestor" and ask `findall(Y, related(ann, Y), L)`. What happens if you forget `X \== Y`?

2. **List predicates.** Write, from scratch and without the library, `last_two(L, X, Y)`, `remove_duplicates/2` that keeps the *last* occurrence of each element, and `rotate(L, N, R)` which moves the first N elements to the end. Check each in at least two directions where that is meaningful, and say which are deterministic by looking at whether the answers end in ` .` or `.`.

3. **Shortest river crossing.** Change `solve/3` from depth-first to breadth-first search so that the answer is guaranteed shortest. Hint: keep a queue of `Path-State` pairs and append the successor states to the end; use `findall/3` to generate successors of a state and `memberchk/2` against the visited list to avoid repeats. Then adapt it to a different puzzle (for example the two-jug problem with 3- and 5-litre jugs, measuring 4 litres).

4. **A date parser.** Write a DCG that parses text such as `"12 March 2026"` and `"2026-03-12"` into `date(Year, Month, Day)` with the month as a number between 1 and 12. Reuse `digits//1` from the calculator grammar. Make `phrase/2` fail on `"32 March 2026"` by checking the day range in a `{ }` block. Run the grammar *backwards* with `phrase(date_text(date(2026,3,12)), Codes)` and see what you get.

5. **Prolog as a service.** From Lisp, write `(defun ancestors-of (name) ...)` that returns the ancestors of a person as a list of strings, using `family.pl` and `prolog:query`. Then define a Prolog predicate in Lisp, `word_count(+String, -N)`, using `prolog:define-predicate`, and call it from a Prolog rule `long_text(S) :- word_count(S, N), N > 5.`

## Where next

The full reference is built into the system: `:doc prolog-manual` covers the language, the library, the Listener commands and the editor mode, and `docs/design/prolog.md` in the source tree describes the engine (how terms, the trail and choicepoints work, and why the first-argument check makes list recursion deterministic). The bundled `examples/16-prolog.lisp` shows the same programs driven from Lisp. The next chapter turns to a language at the opposite extreme from Prolog's declarative style: Forth, a threaded-code stack machine that is small enough to hold in your head.
