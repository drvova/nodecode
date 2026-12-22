# Differential fuzzing against Janet

`gen.janet` writes a deterministic Janet program of many small random cases (numbers with
int/float edge cases, NaN, -0.0 and 2^53, strings and buffers, arrays, tables and structs,
destructuring, closures, fibers and yield, errors and protect, pegs, string/format, and through
`gen-lib` the library functions the rest never reach: buffer bits and binary pushes, array,
table and struct helpers, keyword and symbol slices, the less common math functions,
combinators, threading macros and walkers). Each case
prints `## i` and then its value (dictionaries as sorted pairs) or its error.

With `GEN_SET=2` the second set of templates is used instead: macros and quasiquote, loop
verbs and modifiers, `match`, `varfn`/`var`/`set`, pegs and string search on fixed inputs,
marshal round trips, sorting and grouping, keywords and symbols, `int/s64` and `int/u64`
arithmetic, math functions, table and struct prototypes, and nested `protect`/`try`. A case may
need top-level forms (`defmacro`, `varfn`); the generator prints those before the case. Any
other `GEN_SET` value mixes both sets.

`run.sh` builds the generator once with janetc, then for each seed generates a program, runs
it with a reference Janet 1.43.1 and with `janetc run`, and compares stdout:

```
GEN_SET=2 JANET=/path/to/janet janetc/fuzz/run.sh [FIRST_SEED] [BATCHES] [CASES_PER_BATCH]
```

Programs whose outputs differ are kept in `$FUZZ_OUT` (default `./fuzz-out`) as
`seed-S.janet`, `seed-S.janet.janet.out` and `seed-S.janet.janetc.out`, and the differing case
numbers are printed. To minimise one, copy its case line (the line after `(print "## i")`)
into a file of its own and shrink it while the two outputs still differ. Exit status is 1 when
any batch differs. A batch of 150 to 300 cases takes one to three minutes; most of it is the
Chez compile of the generated program.

Addresses (`0x...`) are masked before comparing.

The generator avoids known, accepted differences: bit operations on out-of-range numbers
(a C cast, undefined behaviour), sorting arrays holding NaN (excluded from the first round, before
janetc used boot.janet's quicksort), comparing an `int/s64` with an `int/u64` (Janet orders them by the addresses of
their type objects), `macex` of macros that make gensyms (the counters differ) or that splice
core function values into their expansion (`++`, `+=`, `case`, the `loop` family, `try`: Janet
prints `<function +>`, janetc an address for some of them), and `macex` of `match` and of the
`ev/` spawning macros (janetc compiles them itself and has no run-time expansion for them, so
they stay unexpanded), and setting a local `var` to an operation of three or more operands that
reads it (Janet computes in the variable's register: `(set w (- 10 w w))` gives 0 for w = 3).

Macros that build code with `tuple` are compared (`gen-macro`): a tuple made at run time is a
paren tuple, so a call, and janetc accepts a paren tuple wherever Janet takes any tuple
(parameters, `let` and `loop` bindings, `try`'s catch binding).

Coverage of the templates is measured statically: a name counts as covered when it appears in
a string literal of `gen.janet`. Of the 608 Janet root bindings that janetc defines in
runtime.sls or prelude.janet, the templates named 155 before `gen-lib` and 350 after it. Most
of the 258 left are I/O, OS, networking, event loop, bundle, debugger and module bindings,
which a deterministic single-process program cannot compare.

## Stack traces

`gen-trace.janet` writes small programs that end in an uncaught error: nested, mutual and self
recursion, tail and other calls, returns with `break`, closures, functions passed as values, `&`, `&opt`, `&named` and
`&keys` parameters, destructuring, errors in the callbacks of map, filter, sort-by and the like
and in every loop form, fibers and coroutines, re-raised and propagated errors, `try`, `protect`,
`defer`, `with` and their relatives, tasks, user macros, threading macros, `short-fn`, imported
modules (some fail while loading), macros that fail, code run by `eval`, `eval-string`, `compile`,
`dofile` and `require`, fibers that wait for a child, and errors of builtins as well as `error`. Line breaks and
columns are random. Some programs print `debug/stack` or `debug/stacktrace` on the way.

`run.sh` ends with `$FUZZ_TRACES` of them (default 100, 0 for none), seeded with FIRST_SEED, and
compares stdout, exit status and stderr without the frames of boot.janet and C functions (for a
program that evaluates code, those of its executable too, which interprets that code); with
BATCHES 0 it runs only these. A program takes a fraction of a second, since each is small. One
that differs is kept as `t-S-I.janet` (with the module `m-S-I.janet` it imports, if any).

The generator avoids what is known to differ (README.md, "Limited VM introspection"): a tail call
never has a wrong argument count. A
macro does not fail in a program that evaluates code or assigns a top-level function, since a
macro sees neither while the program is built, nor after forms that print, since it prints first.
