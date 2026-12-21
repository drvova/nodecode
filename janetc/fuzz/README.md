# Differential fuzzing against Janet

`gen.janet` writes a deterministic Janet program of many small random cases (numbers with
int/float edge cases, NaN, -0.0 and 2^53, strings and buffers, arrays, tables and structs,
destructuring, closures, fibers and yield, errors and protect, pegs, string/format, and through
`gen-lib` the library functions the rest never reach: buffer bits and binary pushes, array,
table and struct helpers, keyword and symbol slices, the less common math functions,
combinators, threading macros and walkers). Each case
prints `## i` and then its value (dictionaries as sorted pairs) or its error.

`run.sh` builds the generator once with janetc, then for each seed generates a program, runs
it with a reference Janet 1.43.1 and with `janetc run`, and compares stdout:

```
JANET=/path/to/janet janetc/fuzz/run.sh [FIRST_SEED] [BATCHES] [CASES_PER_BATCH]
```

Programs whose outputs differ are kept in `$FUZZ_OUT` (default `./fuzz-out`) as
`seed-S.janet`, `seed-S.janet.janet.out` and `seed-S.janet.janetc.out`, and the differing case
numbers are printed. To minimise one, copy its case line (the line after `(print "## i")`)
into a file of its own and shrink it while the two outputs still differ. Exit status is 1 when
any batch differs. A batch of 150 to 300 cases takes one to three minutes; most of it is the
Chez compile of the generated program.

Masked before comparing: addresses (`0x...`), and the second half of "could not find method
:op for x or :rop for k" when k is a small integer, since Janet compiles such an operation
with a constant operand to an immediate instruction whose error names only x (janetc does
not track which operands are constants at run time).

The generator avoids known, accepted differences: bit operations on out-of-range numbers
(a C cast, undefined behaviour), sorting arrays holding NaN (the two sort algorithms place it
differently), and reading a local `var` in the same call that later changes it (Janet reads
the register when the call is made). Not avoided but known: a zero product of integer-valued numbers, as in
`(* 0 -5)`, is positive zero in janetc and negative zero in Janet; it shows only through
`math/atan2`, a division by it, or `%f`.

Coverage of the templates is measured statically: a name counts as covered when it appears in
a string literal of `gen.janet`. Of the 608 Janet root bindings that janetc defines in
runtime.sls or prelude.janet, the templates named 155 before `gen-lib` and 350 after it. Most
of the 258 left are I/O, OS, networking, event loop, bundle, debugger and module bindings,
which a deterministic single-process program cannot compare.
