# janetc: Janet -> Chez Scheme -> native code

An ahead-of-time compiler, written in Chez Scheme. It reads `.janet` source, lowers it to an
R6RS top-level program, and compiles that program at `optimize-level 3` into native machine code.

```
scheme --script janetc/janetc.ss run       [-o DIR] prog.janet [args...]   # compile natively, then run
scheme --script janetc/janetc.ss build     prog.janet [-o DIR] [--exe]
scheme --script janetc/janetc.ss --emit-ss prog.janet             # print the generated Scheme
janetc/test/run.sh                                                # golden tests, .so and executable (each run killed after JANETC_TEST_TIMEOUT s, default 120)
janetc/test/cache.sh                                              # runtime object cache: stale sources, concurrent builds
```

`build` writes `DIR` (default `./prog.build`):

| file         | what it is                                                                                  |
|--------------|---------------------------------------------------------------------------------------------|
| `prog.ss`    | generated R6RS program, `(import (chezscheme) (janet runtime))`                             |
| `prog.so`    | the linked libraries' objects followed by the program's; `scheme --program prog.so`         |
| `prog.boot`  | `--exe`: `make-boot-file` of petite.boot, the libraries' objects (all without their export data when the program does not link the compiler, see Performance) and `prog-exe.so`, a variant of the program that registers itself as `scheme-start` |
| `prog`       | `--exe`: standalone executable. A C launcher embeds the boot file, links `kernel.o`, and runs the program through `Sscheme_start`. Its exit status is the program's |

Requires Chez Scheme 9.5+ with `scheme.h` and `kernel.o` (Debian: `chezscheme chezscheme-dev`), plus
`liblz4-dev` and `uuid-dev` for `--exe`. Set `CHEZ_LIB_DIR`, `CC` or `JANETC_LDLIBS` if your layout
differs. The launcher hands Chez the boot image through `memfd_create` on Linux, and through an
unlinked `mkstemp` file elsewhere, and on Windows through an `_O_TEMPORARY` file that Windows
deletes on close. It emits Mach-O symbol names on macOS and COFF `.rdata` on Windows, and links
Chez 10's `libkernel.a` as well as 9.5's `kernel.o`. On Windows (MinGW, `ta6nt`) it expects Chez's
static `libz.a` and `liblz4.a` beside `libkernel.a`.

## Layout

- `lib/janetc/reader.sls`: the compiler's entry to the Janet reader, which lives in the runtime
  (`janet-read`) so compiled programs get `parse` and `parse-all`. Handles `()`, `[]`, `{}`, `@[]`,
  `@()`, `@{}`, `"..."`, `` `...` `` (reindented and EOL-trimmed as parse.c does), `@"..."`,
  `:keywords`, numbers (a port of strtod.c: `0x`, `16r`, `_`, `e`, radix `&` exponents, hex `p`),
  `true/false/nil`, `#` comments, `' ~ , ;` and `|` (short-fn takes `$0` up to `$9999`).
  As in Janet, collection literals read as real structs, tables, arrays and buffers, so macros
  receive ordinary values.
- `lib/janetc/lower.sls`: lowering from Janet to Scheme, plus compile-time macro expansion.
- `lib/janet/runtime.sls`: the value model and builtins that every compiled program links against.
- `janetc.ss`: the CLI driver and the native build pipeline.
- `lib/janet/cmod.sls` and `lib/cmod/`: the bridge to native (C) Janet modules, linked only into
  programs that import one (see "Native C modules" below). `lib/cmod/janet.h` and `janetconf.h`
  are Janet 1.43.1's headers (MIT licence, copyright Calvin Rose), vendored unchanged.
- `cli/janet.janet`: a janet-compatible command-line program, written in Janet and compiled by
  janetc like any program (see "The janet CLI" below).
- `fuzz/`: differential fuzzing against a reference Janet binary (see `fuzz/README.md`).

## Value model

| Janet           | Chez                                                                                       |
|-----------------|--------------------------------------------------------------------------------------------|
| `nil`           | `(void)`. `nil` and `false` are the only falsy values                                      |
| number          | Chez number. Integers stay exact within ±2^53, where doubles are exact, and become flonums beyond that. `/` gives a flonum when the result is not an integer. Float arithmetic may give a flonum of integer value (`(+ 0.5 0.5)`), which is that integer wherever one is read |
| string / symbol | string / symbol                                                                            |
| `:kw`           | interned `jkw` record                                                                      |
| `[..]` tuple    | vector. A quoted paren form is a list, and the runtime accepts both                        |
| `@[..]`         | `jarray`, a growable vector                                                                |
| `{..}` / `@{..}`| `jdict`, an open-addressed hash table laid out slot for slot as Janet's struct or table, with its prototype |
| `@".."`         | `jbuffer`, a growable bytevector                                                           |
| fiber           | `jfiber`, driven by one-shot `call/1cc` continuations                                      |

## Lowering

- **Names.** Janet `x` becomes `$x`, and compiler temporaries start with `%`. A Janet name can never
  capture a Chez primitive or a temporary.
- **Blocks** are lowered in order. `def`/`var` become nested `let*`, and runs of neighbouring
  `defn` become one `letrec*`, so the functions in a run can call each other; a name defined again
  starts a new run, so the redefinition shadows the first from there on. After a top-level
  `(setdyn :redef true)` (a literal value), and until `(setdyn :redef nil)`, a top-level `def` or
  `defn` keeps its value in a `:ref` array, the one of the earlier definition of the name under it,
  so earlier code sees the new value. `set` becomes `set!`,
  and `(set (ds k) v)` becomes `put`. The whole file is one block, run by `jmain`. `jmain` prints an
  uncaught error and exits 1. An uncaught yield or other signal of a top-level form is printed and
  ends the program likewise; from `main`, a yield is printed and `main` goes on, and another signal
  is the exit status.
- **Argument order.** Arguments are evaluated left to right, as in Janet. Chez leaves the order open,
  so the lowerer binds temporaries to enforce it.
- **Safety.** The program is compiled at `optimize-level 3`, but the runtime library is compiled at
  level 2, and whole-program compilation keeps each library's own level. Generated code only uses
  raw primitives it has guarded (fixnum fast paths, `pair?` before `car`). Everything else goes
  through the checked runtime, so a misuse is a Janet error that `try` can catch, not a crash.
- **Arithmetic and comparison.** Binary `+ - * < > <= >= =` get an inline fixnum fast path that falls
  back to the checked generic op. Integer results are normalized to the ±2^53 range.
  `div`, `mod` and `%` are variadic like Janet's (`(mod x 0)` is `x`, `(% x 0)` is NaN); `band`,
  `bor`, `bxor`, `bnot`, `blshift`, `brshift` and `brushift` work on 32-bit integers with the VM's
  range errors. `compare`, `<` and friends follow `janet_compare`'s total order: by type, then
  by value, tuples element-wise (functions and C functions share one rank), and
  structs by capacity, hash, entries and prototype. `hash` gives Janet's numbers for whatever it
  hashes by value.
- **Tables and structs** follow `table.c` and `struct.c`: Janet's hashes, capacities, probing and
  resizing, with a removed entry's slot left marked until the table is next resized. So `keys`, `pairs`, loops, printing,
  `marshal` and `merge` go in Janet's order whatever happened to the table before, and a loop that puts,
  deletes or clears as it goes visits what it visits in Janet. What Janet hashes by address
  (tables, arrays, buffers, functions, fibers and abstract values) gets the hash of a number
  handed out the first time it is a key or is hashed: the order of such keys is not Janet's, which itself
  changes from run to run, but a program that does the same gets the same.
  An environment has one more source of order: Janet's compiler puts `:macro-form` and
  `:macro-lints` in it and removes them again at every macro expansion, which moves the resizes;
  janetc does not, so the order of a whole environment (`(keys (curenv))`) can differ. That
  of each of its entries is Janet's.
- **Numbers.** `math/rng`, `math/rng-int`, `math/rng-uniform`, `math/rng-buffer`,
  `math/random` and `math/seedrandom` (integer or byte seed) use Janet's xorwow generator and
  seeding; `math/gamma` and `math/log-gamma` use a Lanczos approximation. Also `range` (as
  `janet_core_range`), `memcmp`, `abstract?`, and `int?`/`nat?` checking the 32-bit range.
- **Calls.** A call to a known `defn` or builtin is emitted directly. Any other callee is tested with
  `procedure?`; if it is not a procedure, a table, struct, array, tuple or keyword in call position
  is treated as a lookup.
- **Special forms.** `fn` (with patterns, `&opt`, `&` rest, `&keys` and `&named`), `defn`, `def`,
  `var` (and the private `-` variants), `let`, `do`, `if`, `when`, `unless`, `cond`, `case`, `match`,
  `and`, `or`, `while`, `for`, `repeat`, `each`, `eachk`, `eachp` (including `each` over a fiber),
  `loop`, `seq`, `generate`, `coro`, `break`, `try`, `quote`, `quasiquote` (nested, with Janet's
  unquote levels), `upscope`, `as-macro`, `->`, `->>`, `++`, `--`, `+=` and the other compound
  assignments, `|` short fns, and `;` splice in calls. Paren tuples destructure like bracket tuples.
- **def in expression position.** A `def`/`var` used as a value (`(def a (def b 1))`, a call
  argument) binds in the enclosing scope; in an `if`, `while` or `cond` test it is visible in the
  branches and body. `try`'s catch binding may be empty (`([] ...)`); with `[err fib]` the body runs
  in a fiber, as in boot.janet, and `fib` is that fiber.
- **break.** `break` leaves the innermost loop, or returns from the function when used outside a loop.
  A construct that contains a `break` is wrapped in a one-shot escape continuation; constructs
  without one cost nothing extra.
- **loop.** `loop`, `seq` and `generate` take the verbs `:in`, `:keys`, `:pairs`, `:range`, `:range-to`,
  `:down`, `:down-to` and `:iterate`, and the modifiers `:while`, `:until`, `:let`, `:before`,
  `:after`, `:repeat`, `:when` and `:unless`. They are rewritten into internal loops.
  As in boot.janet, a one-term `:down [n]` counts down to 0, and a nil limit makes `:range` endless
  and `:down` empty. As for-var-template, a loop whose step is not above 0 runs no iteration
  (`:down` subtracts the step).
- **Sequences.** `next`, `in`, `each`, `keys`, `values` and `pairs` walk a fiber by resuming it (key 0,
  the last yielded value), so the prelude's sequence functions (`take`, `drop`, `take-until`,
  `drop-until`, `partition`, `mean`, `filter`, `find`, `frequencies`, `distinct`, ...) accept fibers.
  `take`/`drop` (and the `-until` forms) on a dictionary return a table; keywords and symbols are
  byte sequences.
- **match.** In a pattern, a symbol binds (a repeated symbol must match an equal value) and `_` ignores.
  `(@ x)` compares with `x`, `'x` matches the literal `x`, and `(pattern guard ...)` adds conditions.
  Tuple and array patterns match indexed values at least as long as the pattern; `& r` binds the rest as
  a tuple and a trailing `$` requires the exact length. Struct patterns match dictionaries that hold every
  key. Anything else is compared with `=`. Guards run as soon as their pattern binds, not after the whole
  pattern as in Janet, so a guard cannot name a symbol bound later in the same pattern.
- **main.** As the janet CLI does for a script, a program whose top level binds `main` (itself,
  or through `use`) calls it with `(dyn :args)` once its top-level forms have run; `run` takes
  the arguments after the program's name.
- **Modules.** `(import ./path)` (with `:as name`, `:prefix "p/"`, `:only [names]`, `:export true`
  or `:fresh true`) and `(use ./path ...)` compile the module's forms in place, once however many
  modules import it, as Janet's module cache does. A module is lowered in a scope of its own: it
  sees the core and its own imports, not its importer's names, and its top-level names get
  Scheme names of their own, so equal names in two modules never meet and a function shows its
  own name. Its public names (macros included) enter the importer's scope under the prefix; only
  `:export true` passes them on. Its forms run with a new environment as the current one, as under
  Janet's `require`: `(dyn :current-file)` is the module's path, its `setdyn`s stay there, and
  `eval`, `dyn` and `macex` called while it loads see its definitions.
  An import binds names when it runs, as in Janet: the forms after its top-level form see them,
  the rest of the form it stands in (a function, `do`, `let`, `when`, ...) does not and reports
  an unknown symbol. The names of an import that may not have run (in a function or a branch) are
  looked up in the environment, and are unknown symbols until it has; a macro among them is taken
  as defined. A module imported inside a form is compiled with the program and loaded when the
  import first runs, and a compile error in it is reported then. A run-time `require` or
  `import*` of a module loaded this way gives the same instance, and `module/cache` holds it.
  How an import is resolved is decided at one place, `import-mode` in `lib/janetc/lower.sls`:
  1. *Static*: the build finds the file as `module/find` would with Janet's own `module/paths` (and
     the build's syspath), it is a `.janet` file, and the import has no option of `dofile`'s or
     `:loader`. The module is compiled with the program and the import does not search when it runs.
     An import that is run from its source (see "Runtime eval") gets the compiled module too,
     whether or not its file is there.
  2. *Checked*: as static, but the program's text names, before the import (anywhere, for an
     import inside a form), what can change the module system: `module/paths`, `module/loaders`,
     `module/cache`, `module/loading`, `module/add-paths`, `module/add-file-extension`,
     `module/add-syspath`, or the `:syspath`, `:module-*` dynamic bindings. The import then runs
     boot.janet's `import*`, with its search, cache and loaders. When these end at the `:source`
     loader with a file that was compiled in and has not changed on disk (or is not there), the
     compiled module is run, otherwise the file is loaded through runtime eval. The module's names are read
     through its entries, since another module may have been given.
  3. *Run-time*: everything else (no such file at build time, another loader's file, other
     options). `import*` runs, the file goes through runtime eval, and names under the import's
     prefix are looked up in the environment as they are used.

  Imports in code given to `eval`, `dofile` or `run-context` always call `import*`.
  A module that may end early, because a top-level form of it yields, signals or calls `quit`,
  is compiled as a function: the rest of it does not run, and the import then takes the names
  defined so far or ends the importing form, as boot.janet's `dofile` makes it.
- **Compile errors and warnings.** A program that does not parse or compile is reported on stderr as
  Janet does (`file:line:col: compile error: ...`), and `build` stops with status 1. Janet runs each
  top-level form before it compiles the next, so `run` then runs the forms before the error (an
  imported module's too), prints the error and exits with 1. An error in a macro is reported
  with the stack frames of the macro and of what it called. Janet's limits hold: 200 macro
  expansions in a row, forms nested 1024 deep in expansions, 256 functions made directly in one
  function or top-level form. Warnings of the `:normal` level and below (a binding that
  shadows a macro, a deprecated binding, wrong `&named` arguments, `maclintf`) are printed on
  stderr when the program is built, before anything runs.
- **Macros.** `defmacro` bodies are lowered and `eval`ed at compile time, in an environment holding the
  same runtime library. Top-level `defn`s are evaluated there too, so macros can call them, and
  top-level `def`/`var` values are computed there the first time a macro reads them (so top-level
  side effects do not run at compile time unless a macro needs the value). When a macro assigns a
  top-level `var` (a number, string, keyword, boolean or nil), the program replays the assignment
  before the top-level form whose expansion made it, as Janet observes it (issue #1191). A name
  defined again gets a Scheme name of its own, so earlier functions, and values macros unquote,
  keep the earlier definition. A
  top-level `(eval 'form)` or `(eval name)` (name a top-level `def` of a quoted form) whose form
  is a `def`, `var` or `defn` is compiled in place, so later code sees the binding; when the
  environment evaluated in has a true `:debug`, such a `defn` records `:source-form`.
  Macros expand in source order. `(defn name :macro ...)` and `(def name :macro (fn ...))` at top
  level define macros too. In the rest of the form that defines it (an `upscope`, a `do`, a form
  given to `eval`) a macro is a function, as Janet compiles that form first. A macro may put any value into its expansion. A program is written to
  a file, so there the value becomes a reference: to the builtin or the top-level definition it
  came from, or else to a program-level variable, set before the top-level form to a copy built
  from the compile-time value (one per value, so identity and sharing hold). A closure is
  compiled natively from its source form over the values it captured, a captured `var` being
  shared by the closures of one activation; tables, arrays and buffers are rebuilt (cycles
  included); abstract values (pegs, channels) go through `marshal`. A fiber made at compile time,
  or an abstract value janetc cannot marshal (`core/rng`), is a build error.
  Janet expands a macro after the forms before it have run; here it runs as the program is built.
  It gets the same state all the same: of a definition whose value or contents an earlier form
  may have changed (`run-effects!` in `lib/janetc/lower.sls` works that out from the code those
  forms reach), or whose value depends on the run (the clock, files, printing), the build knows
  no value, so a form with a macro that reads it is compiled as the program runs, from its source
  text. So is one with a macro that calls `eval`, `compile`, `require`
  or `import*`, or uses `curenv` or the entry of a symbol. What a macro itself assigns to the
  program's vars, or adds to and removes from its arrays, tables and buffers, is done again in the
  program before the form, if it is plain data; else that form too runs from its source. The other
  forms are compiled ahead of time. A quoted array, table or buffer
  literal is likewise one object, the same at each evaluation, as in Janet.
- **Core names.** A program may define any name Janet's core has (`defmacro`, `defn`, `def`,
  `var`, or through `use`) without changing what core functions and macros do, as in Janet,
  whose core is compiled first. Prelude definitions are bound under names no Janet source can
  spell (`core-sym` in `lib/janetc/lower.sls`), prelude code sees only those, and a plain name in
  the program or in a module means the core definition until that file defines it. The plain symbols of a
  macro's expansion resolve in the program, also as in Janet: boot.janet's `try` and `protect`
  expand to a plain `let` and `match` to a plain `and` and `=`, so a program's own `let`, `and` or
  `=` applies there. As `compile.c`, a macro is looked up in the environment only: a local
  variable does not hide the macro of its name.
- **varfn.** boot.janet's: the form rebinds the function in the name's environment entry
  (`@{:ref @[f]}` with the metadata) as it runs, and the top-level forms after it see the name as
  a var read from that array. So a name used in the form that holds the `varfn` is unknown, a
  name already defined by `def` or `defn` keeps its value, and a `varfn` run inside a function
  rebinds the name in the environment of the running fiber: after an import, a module's function
  makes or rebinds a name of the importer's, as in Janet. Macros see the function too. When it is not certain that an earlier form ran a `varfn` (it was
  nested in one), later uses of the name are looked up in the environment as they run.
- **sort.** `sort`, `sort-by`, `sorted` and `sorted-by` are boot.janet's quicksort, so elements
  that compare equal end up in Janet's order.
- **Runtime macro expansion.** `macex` and `macex1` are boot.janet's, in the prelude. When a
  program uses them, or runtime eval, the compiler also compiles its `defmacro`s into it and puts
  them in the environment, so `(dyn 'name)` gives `@{:macro true :value f}` and `macex1` and
  `eval` expand them; other programs carry no macro code. janetc compiles the core macros itself
  or from templates of its own; ports of their boot.janet definitions (`macex-boot-macros` in the
  prelude) give `macex1` and `dyn` Janet's expansions. They cover every macro of boot.janet
  except `ffi/defbind` and `ffi/defbind-alias`, as janetc has no FFI.
  A quoted `'[]` is an empty bracket tuple, kept apart from `()` (as `walk` and the parser keep it).
- **Order of evaluation** is Janet's: arguments left to right, each variable among them read
  only once all are evaluated (`(print x (++ x))` prints the new value twice). One accident of
  Janet's registers is not reproduced: setting a local `var` to an operation of three or more
  operands that reads it, `(set w (- 10 w w))`, computes in the variable's register there, and
  gives 0 for w = 3 where janetc gives 4.
- **Limited VM introspection.** Nothing is recorded on the call path: `debug/stack`,
  `debug/stacktrace` and the uncaught-error report read a fiber's frames from its continuation.
  Each call carries a source annotation that indexes a site table (its function, line and
  column), kept as inspector information for the program's code only, so a call costs nothing
  for it; a function entered by a tail call runs below a marker frame, its "(tail call)".
  `debug/stack` gives the frames innermost first, with `:name`, `:function`, `:locals` (the
  Janet variables in scope at the call), `:source`, `:source-line`, `:source-column` and
  `:tail`, and for a function that runs as bytecode (below) `:pc` and `:slots`. In a program that
  refers to `debug/stack`, each path of a native function ends with a call that takes its
  variables and itself, so that Chez keeps them; other programs have no such calls.
  Names, files, positions and tail calls are Janet's, checked by `fuzz/gen-trace.janet`,
  including the frames of constructs that run in place here but in a fiber or a function there
  (`try` without a fiber binding, and `while` for a loop that creates a closure). Different from
  Janet:
  - boot.janet and C functions get no frames, but `debug/stack` its own. Nor does `error`, or
    another of the core functions Janet assembles, called through a value.
  - A tail call with a wrong number of arguments fails after its caller's frame is gone.
  - Janet does not record the position of a `resume`, so a fiber waiting for a child it resumed
    is shown at the call it made before, as here; when a branch decides which call that was,
    the position is that of the last one in the source.
  - `:function`, `:pc` and `:slots` are missing for the thunk of the program's own top-level
    forms, which is no function here. In a function that does not run as bytecode, `:locals` has none
    of the names a macro generated, and no value for a variable Janet's optimizer has reused the slot of; it has a variable that only its own
    updates read, and lacks a function's own name where the function does not use it and a
    variable, read by nothing, that holds a call's result (Janet has it if the call wrote its
    register). In an
    executable, native code of `eval` has frames but no `:locals`: Chez's interpreter runs it.
  - Janet shows `pc=N` instead of a position for code that `compile` was given no source for.
  - Janet's compiler removes an operation (arithmetic, comparison, `in`, `get`, `length`, ...)
    whose result no later instruction reads, together with its error, so `(do (+ 1 nil) 2)` is 2.
    Whether one is read depends on the registers Janet assigns, so an error can stay in unused
    code. The compiler finds the same operations by running its port of Janet's bytecode compiler
    over each top-level form. Where the port rejects a form, or one tests a constant whose value
    is not known at compile time, the operations stay and raise.
- **Stepping and breakpoints.** What `debug/step`, `debug/break`, `debug/fbreak` and the debugger
  stop at, and the `:pc` and `:slots` of a frame, are the VM's instructions. So a program that
  names one of `debug/stack`, `debug/step`, `debug/break`, `debug/unbreak`, `debug/fbreak`,
  `debug/unfbreak`, `debugger`, `debugger-on-status` or `debugger-env`, in its own text or a
  module's, runs its functions as Janet's bytecode, from their recorded sources, on the
  interpreter `asm` uses; its variables are shared with the native code of its top-level forms
  as under "Interpreted fibers". `eval`, `compile` and what `dofile` and the `janet` program run do
  the same when the file or the form names one, and for every form compiled in an environment
  whose `:debug` is true, as `janet -d` sets it. Other programs pay nothing. `debugger-env` has
  boot.janet's dot commands (`.break`, `.breakall`, `.bytecode`, `.clear`, `.clearall`, `.disasm`,
  `.fiber`, `.fn`, `.frame`, `.locals`, `.next`, `.nextc`, `.ppasm`, `.signal`, `.slot`, `.slots`,
  `.source`, `.stack`, `.step`). Limits: boot.janet's functions are native here, the dot commands
  too, so they have no instructions to show, and `debug/fbreak` on one breaks as it is entered
  whatever the pc (as for `trace`, in a call written with its name). The same holds for a function
  janetc's port of the bytecode compiler rejects, and for one defined at the REPL without `-d`
  before the first form that names one of the functions above.
- **Bytecode.** `asm` assembles Janet's assembly format (asm.c) into 32-bit instruction words, run
  by a port of vm.c's bytecode interpreter; `disasm` gives the full description of such a function.
  `:o` runs a smaller optimizer than bytecode.c's (block-local constant folding into `ldi`,
  dead-load removal, slot compaction). Functions janetc compiles natively have no bytecode
  of their own. When a program mentions `disasm`, each top-level function keeps its source
  form, and the first `disasm` of it compiles that form with a port of compile.c, specials.c
  and bytecode.c's optimizer (library `(janetc bytecode)`, linked only into such programs), so
  `:bytecode`, `:constants`, `:sourcemap`, `:symbolmap`, `:slotcount`, `:environments` and
  `:defs` match Janet's and `(asm (disasm f))` works. The boot.janet macros janetc lowers
  itself (`try`, `loop`, `seq`, `catseq`, `tabseq`, `generate`, `coro`, `ev/spawn`,
  `ev/do-thread`, `ev/spawn-thread`, `short-fn`, `match`, besides `defn`, `cond`, `each`, ...)
  are expanded there by ports of their boot.janet definitions. A nested `(fn ...)` written in a top-level function's source records the
  path to its form, so `disasm` of such a closure gives the funcdef Janet's compiler makes for
  it inside that function (as in Janet, its upvalues refer to the enclosing frame, so `asm`
  of it alone does not run); this costs a thunk and a weak-table entry per closure created,
  in programs that mention `disasm` only. Functions whose form is not reproduced (closures
  janetc builds from macro output, or forms the port rejects)
  fall back to only `:min-arity` (and, for a fixed-arity function, `:arity`, `:max-arity`
  and `:vararg false`).
- **Runtime eval.** `eval`, `eval-string`, `compile`, `curenv`, `run-context`, `dofile`, `repl`,
  `flycheck`, `make-env` and `import*` work in every program: each output is linked with janetc's
  own reader and lowering (`(janetc lower)`, linked with the runtime) and the prelude
  source. At run time a form is
  lowered exactly as at build time and run by Chez's interpreter (`interpret`, part of
  petite.boot, so no compiler boot file is added), in the environment the macros use. Free
  symbols resolve through the environment table: the program's top-level `def`s and `defn`s are
  there (as their `:value` entries), and so are the definitions earlier `eval`s made; prelude
  functions and macros are loaded the first time a form mentions them. `compile` returns a
  function, or `@{:error msg}` when lowering fails, and collects `maclintf` warnings into its
  `lints` argument. `curenv` walks the fiber's environment and its prototypes (the program's
  environment inherits from `root-env`); an environment that does not reach `root-env` sees no
  core names. `run-context`, with all its options, `eval-string`, `dofile`, `repl`, `flycheck`,
  `require` and `import*` are boot.janet's definitions, in the prelude, over `parser/*`, `compile`
  and fibers, so the options of `run-context` pass through `dofile` and `import`. As in
  `specials.c`, a definition's entry is made when the form is compiled and gets its value when it
  runs; under `:redef` in the environment the value is in a `:ref` array. 
  Compiled code binds names statically, and still sees what evaluated code defines, by Janet's
  rule: a form is compiled when the top-level forms before it have run, and what it was compiled
  with stays. The forms after one that may evaluate code or change the environment (its code
  reaches `eval`, `compile`, `curenv`, `setdyn` of a symbol, ...) are guarded. Before such a form
  runs, the entries of the names it mentions are compared with what it was compiled for. A
  definition made before that point and made again since gives its new value to the form, and
  functions defined earlier keep the old one; a name the build does not know is read from its
  entry. If a name has become a macro or is none any more, if a name of Janet's core was defined
  again, or if a call has an argument count that Janet refuses at compile time, the rest of the
  program is run from its source text, which every such program contains, by `run-context`. A
  form that cannot be compiled ahead of time because it has an unknown name runs from its text alone.
  A program without such a form, and the forms before the first one, have none of this. Elsewhere it
  costs one check per top-level form, and nothing within functions: a function reads the values
  its form was given. Measured with Chez 9.5.8: a loop over top-level names runs as fast as
  before, and a program of 1200 definitions after an `eval` takes about twice as long to build and
  is 5% larger.
  Code given to `eval` or `compile` may hold any value (functions, tables, fibers, channels,
  ...): it is a constant there, the same object; an unquoted table, array or buffer is, as in
  Janet, a constructor. A program that names one of these functions (or calls `dyn` on a quoted symbol) keeps each of
  its own top-level `var`s in a Janet var entry `@{:ref @[v]}` with its attributes, as
  `specials.c` varleaf does: the program reads and writes the ref array, so `(eval '(set c 5))`
  changes the program's `c`, and `eval` and `(dyn 'c)` see the program's later `set`s. Other
  programs keep plain Scheme variables and generate the same code as before. Entries that runtime
  eval makes (`def`, `var`, `defn`, and top-level `(eval 'form)` definitions janetc compiles in
  place) record `:source-map` as `[source line column]` from `specials.c`: the source is
  `"eval"` for `eval` and `eval-string`, `compile`'s source argument (nil without one), or the
  path for `dofile`, `require` and `import*`; line and column are those of the innermost
  enclosing form that has a position, -1 when none has.
  `compile`'s lints argument also receives the compiler's own lints from `compile.c`: shadowing
  (`:strict`, or `:normal` for a macro), bindings nothing uses, deprecated bindings, wrong
  `&keys`/`&named` arguments, a `defmacro` or `:macro` in an inner scope, and the branch an `if`
  with a constant condition never takes (`dead code, consider removing ...`), each at the
  innermost enclosing form that has a position, and also when the form has a compile error.
  `eval`, `eval-string` and `dofile` collect none, as in Janet. A condition that is a macro call
  expanding to a constant is not seen as one. `*optimize*` is
  accepted but has no effect. An environment's `:missing-symbol` function supplies a binding
  entry for an unknown symbol, as in `compile.c`; `defglobal` and `varglobal` are boot.janet's.
- **Special forms and macro values.** As in Janet, `def var fn do if quote quasiquote unquote
  splice set break while upscope` keep their meaning in head position even where a local of
  that name is bound. A macro name used as a value is its expander function, boot.janet's for a
  core macro: `(,when a b)` calls it when the code runs and gives the expansion, and
  `(as-macro ,when a b)` expands it. `()`, `[]`
  and `'()` evaluate to one shared empty tuple, as Janet's constant pool makes them one constant;
  `'[]` is a distinct empty bracket tuple. An odd trailing `&keys` or
  `&named` key is dropped (`fiber.c`).
  Cost, measured for `(print "hi")` with Chez 9.5.8 on x86-64 Linux: linking eval into every
  program grows the executable from about 3.32 MB to 3.80 MB and startup from about 35 ms to
  40-45 ms; a first `eval` (which reads the prelude source) brings a run to about 54-60 ms.
- **Tracing.** There is no VM to flag a function, so `trace`/`untrace` (`corelib.c`) record the
  function in a weak table, and every named function (`defn`, `(fn name ...)`) checks on entry
  whether any function is traced; if this one is, it prints `trace (name arg...)` (arguments
  with `%p`) to `(dyn :err)`. Anonymous functions never report. Names resolve statically, so a
  program that never refers to `trace` cannot trace anything, and its functions omit the test.
- **Binding metadata.** Each top-level `def` and `defn` of the program, its imported modules and
  the prelude also puts Janet's binding table into the root environment, so `(dyn 'name)` gives
  `@{:value v ...}` with the keyword (true), string (`:doc`) and struct attributes merged as in
  `specials.c`; `defn` adds boot.janet's `:doc` of `"(name args...)\n\ndocstring"`. In a
  program that uses runtime eval or looks a binding up by name (`(dyn 'name)`, the same trigger
  as `:ref` vars), the program's own top-level `def`, `var` and `defn` entries also record
  Janet's `:source-map` `[source line column]`: the source path as given to janetc and the
  defining form's position. Other programs omit it (their generated code is unchanged), and
  imported modules' and the prelude's entries never record it. Vars are registered (as `:ref` entries)
  only in programs that use runtime eval, and macros are registered only as described under runtime macro expansion.
- **Program dynamics.** `(dyn :current-file)` is the source path as given to janetc,
  `(dyn :args)` is an array of the program path and its arguments (as janet gives a script), and
  `(dyn :executable)` is the janet CLI described below: `$JANETC_JANET` when set, else the path
  baked in at build time when that file exists, else argv[0] (the executable, or the `.so` path
  under `scheme --program`). `janet/version` is `"1.43.1"`, `janet/build` is `"janetc"`.
  `module/expand-path` follows `corelib.c`, with its platform constants: on Windows `\` also
  separates segments and `:native:` is `.dll`, elsewhere `.so`.
- **Fibers.** `resume` saves its continuation as the fiber's caller and jumps in. `yield` saves the
  fiber's continuation and jumps back. An error inside a fiber marks it `:error`. `resume` returns
  that error if the fiber was created with `:e` or `:a`, and re-raises it otherwise. Also provided:
  `fiber/last-value` and `fiber/can-resume?`.

## The janet CLI

`cli/janet.janet` calls boot.janet's `cli-main`, which the prelude has and any program may call, with the
line editor for its prompt: `janet [options] script args...` runs the
script (through runtime eval, so it is interpreted by Chez, not compiled ahead of time) and then
its `main` with the script arguments; `-` reads the script from stdin (an addition: janet itself
rejects `-` as an unknown flag). Options: `-e code`, `-E code args...`, `-l lib`, `-q`, `-n`,
`-N`, `-s`, `-r` (the REPL), `-p`, `-k` (compiles every form without
running it, as `flycheck`: only definitions of functions and macros, `import` and `use` run), `-d`, `-w level`, `-x level`, `-v`, `-h`, `--` and the long names. `-m syspath` sets
`(dyn :syspath)`; `JANET_PATH`'s first entry does the same at startup, and its other entries are
added to `module/paths`. Scripts, `-l`, `-k` and the REPL are boot.janet's `dofile`, `import*`,
`flycheck` and `repl`, and `-d` starts its `debugger` on an error, breakpoint or signal (see
"Stepping and breakpoints").
`-t lib args...` requires `lib` and calls its `main` with the arguments. `JANET_PROFILE` names a
file run in the REPL's environment before the REPL starts; `-R` turns it off. `-c source
[output]` runs `source` and writes its environment with `make-image` (to `source.jimage` when no
output is given), and `-i` loads the script argument with `load-image` and calls its `main`;
functions defined by the script are written as Janet bytecode (runtime eval records their source
forms and environment for marshal), so the image loads in a later janetc process. Without a
script or `-e`/`-E`/`-t` it enters the REPL. `-e` code, `-l` libraries and scripts share one
environment; the dynamic bindings cli-main sets (`:args`, `:debug`, `:lint-warn`, ...) go into
the root environment. The bundle flags (`-b`/`--install`, `-B`/`--reinstall`, `-u`/`--uninstall`,
`-U`/`--update-all`, `-P`/`--prune`, `-L`/`--list`, `-z`/`--bundle-hook`) call the bundle/*
functions as cli-main does (`-m` before them picks the syspath).

The REPL reads lines as shell.c's `getline`. When stdin is a terminal and `TERM` is not `dumb`,
`emacs` or `cons25`, lines are edited in raw mode (termios through the FFI, Linux and macOS;
elsewhere, and when raw mode cannot be set, plain lines are read): left/right, home/end,
ctrl-a/b/e/f, backspace, delete, ctrl-d (end of input on an empty line), ctrl-k, ctrl-u, ctrl-w,
alt-b/f/d/backspace, ctrl-left/right, ctrl-l (clear screen), up/down and ctrl-p/ctrl-n through
the session's history (100 lines, not saved to a file), alt-,/alt-. (oldest/newest), ctrl-q
(cancel the form), ctrl-c (SIGINT), ctrl-z (SIGSTOP), tab completion and ctrl-g (the symbol's
docstring). Tab completes the symbol before the cursor from the REPL environment and its
prototypes, `root-env` among them, and the special forms. Otherwise, as shell.c, a plain line is read and
no prompt is printed; with `-s` the prompt goes to stdout, as boot.janet's `getstdin`. The
editing core is `cli/lineedit.janet`, pure functions over key bytes (tested by
`test/lineedit.janet`); terminal access is `janetc/tty` (`:raw`, `:restore`, `:read`, `:cols`,
`:signal`) and `os/isatty`.

Every `build` first makes sure the CLI is built in the cache (`.cache/<chez>-<machine>/cli/janet`,
`janet.exe` on Windows), rebuilding it when the fingerprint of `cli/janet.janet`, the prelude,
`janetc.ss` and the linked object set changes (recorded in `cli/janet.fp`), and bakes its absolute path into the program as `(dyn :executable)`. This is what upstream
tests that spawn `[janet "-e" ...]` or run scripts need. A program moved to another machine
falls back to argv[0] (or to `$JANETC_JANET`, which overrides the baked path); without a
writable cache, or when the CLI fails to build, nothing is baked.

## Performance

`bench/` holds nine small programs that print a checksum. Wall time of the standalone
executable on the development machine (Linux x86-64, Chez 9.5.8), against the Janet 1.43.1
binary on the same machine; both print the same checksums:

| benchmark     | janetc | janet  | note |
|---------------|--------|--------|------|
| `fib`         | 0.05 s | 0.05 s | recursive calls, integer arithmetic |
| `collections` | 0.12 s | 0.08 s | array/table puts and gets, one table of 300,000 consecutive integers |
| `strings`     | 0.07 s | 0.04 s | buffer building, slicing, split |
| `format`      | 0.16 s | 0.12 s | `string/format`, join, replace, buffer pushes |
| `base64`      | 0.12 s | 0.09 s | base64 and hex by bit operations on buffers |
| `peg`         | 0.04 s | 0.01 s | one grammar matched 300 times |
| `chan`        | 0.05 s | 0.01 s | 50,000 values through a channel |
| `particles`   | 0.11 s | 0.12 s | table and struct simulation, keyword calls |
| `stream`      | 0.09 s | 0.06 s | requests parsed out of a buffer that grows by chunks |

Startup is about 40 ms of these on Chez 9.5 and 28 ms on Chez 10.3 (Janet: 3 ms): the executable
embeds Chez's `petite.boot` (the runtime without the compiler) and builds its heap from it. Nearly
all of it is Chez decoding, copying and collecting the image; `petite.boot` alone takes about 30 ms
on 9.5. What janetc controls is the size of the image, and what it runs before the program, so:

- a program is linked with the compiler (`(janetc lower)`, and the prelude's source) only when it
  can use it as it runs: it names `eval`, `compile`, `require`, ..., uses a macro as a value,
  marshals or disassembles, or looks a core name up by a value (`dyn` of anything but a keyword,
  `load-image-dict`, ...); `compiler-needed?` in `lib/janetc/lower.sls` decides;
- without the compiler, nothing expands Chez code at run time, so `petite.boot` and the runtime
  library are linked without their compile-time information (`strip-fasl-file`), cached beside
  the originals. The registry of core functions (`runtime-builtins`) is made when the runtime
  library is compiled, not read from that information.

A hello program runs 178M instructions on 9.5 (230M with all of it) and 105M on 10.3 (163M), and its
executable is 3.9 MB instead of 4.4 MB (4.1 instead of 6.0 on 10.3). An uncompressed image saves
about 2 ms at 3.7 times the size, so it is not used. With Chez 10, `build --exe` converts
`petite.boot` and the runtime libraries to vfasl
(cached), which loads whole heap segments at once; the program and any library after the first
one holding a closure that Chez 10.3's vfasl writer would duplicate (a static closure on a cycle
of references, found by reading its objects) stay plain fasl. PEG patterns compile once into
closures (on `peg/compile`, or on first use of a pattern value that cannot change: one that holds a
buffer or a table is compiled for each call, as in Janet); the matching loop of the
`peg` benchmark itself takes about 8 ms.
Channels follow `ev.c`'s scheduling order exactly (`ev/take` always suspends, so every take is a
task switch); `test/evorder.janet` holds a trace whose expected output is Janet's own. A task
switch is a pair of one-shot continuation jumps. Fibers carry no exception handler of their own
(a handler in a fiber's extent would be unwound and rewound on every switch); they start on a
continuation captured inside one global handler instead. 500,000 values take 0.11 s, so the
`chan` gap is mostly startup.

The string, buffer and PEG functions read a string or buffer where it is, so a call costs what it
looks at, not the size of the buffer: a parser may search a growing buffer from a position as it
does in Janet (`test/inplace.janet` compares them with Janet's on random inputs). Numbers are
formatted and scanned with fixnum arithmetic where 53 bits of digits suffice and with exact integers
otherwise, never through the C library, so the digits are Janet's on every platform
(`test/textfmt.janet`). A string is one Chez character per byte, four bytes of memory, which is what
string-heavy programs still pay.

A keyword and a struct keep their hash, as in Janet; those of strings, symbols, tuples and numbers
are computed when asked for, which for the short keys programs use costs less than a place to keep
them. A table with many thousands of consecutive integer keys is slower than a table that keeps them
side by side would be, as Janet's hash scatters them over memory: filling and reading one of 300,000
takes about as long as in Janet.

Of twenty-seven programs of 0.3 to 0.7 s written to compare with Janet (startup excluded), all but
three take 0.3 to 0.98 of Janet's time on Chez 9.5; formatting and rebuilding many short strings, header parsing
and base64 are level with it. On Chez 10.3 all of them take 0.3 to 0.96 of it.

`bench/check.sh [N]` is an opt-in regression check, not run by `test/run.sh` or CI: it builds
each benchmark, takes the best of N (default 5) runs of user+sys CPU time, and fails when one is
more than 30% and more than 20 ms slower than `bench/baseline.txt` (`BENCH_TOLERANCE`,
`BENCH_FLOOR` adjust both). The baseline holds Chez 9.5 numbers from the development machine; after
an intended speed change, or on another machine, run `bench/check.sh --update` on an idle machine
and commit the file. For another Chez version set `BENCH_BASELINE` to a separate file.

The linked libraries are compiled once, into `janetc/.cache/<chez version>-<machine>/<fingerprint>`
(or under `$JANETC_CACHE`), where the fingerprint hashes the Chez version, the machine, the build
method, every compile parameter that changes the objects (taken from the same list the build
applies, `linked-libs-settings`) and the bytes of every linked library source, so an edit always
gets new objects whatever the files' modification times; the driver loads them from there too.
Each set is compiled in a temporary directory and renamed into place whole, so an interrupted
build or two builds at once never leave or link a partial or mixed set. Installing a new set
removes stale janetc directories of the same Chez version and machine: object sets beyond the two
most recently used, sets kept by a lost rename race, and abandoned `tmp-*` directories, each only
once unused for an hour; symbolic links and other names are never touched. The native-module shim
(`cmod/`), the CLI and the petite.boot variants live beside the sets, each rebuilt when the
fingerprint of its own inputs changes. A build then takes about 1 s instead of 3.8 s. Without a
writable cache directory every build compiles the libraries into its own `obj` directory, and the
compiler loads those same objects. `janetc/test/cache.sh` checks all of this.

Regression check against `ca48ad6` (medians of 11 runs, same machine, both checkouts built the
same way; compile time is a warm-cache `build --exe`):

| measure              | ca48ad6 | now     |
|----------------------|---------|---------|
| `fib`                | 0.042 s | 0.043 s |
| `collections`        | 0.091 s | 0.095 s |
| `strings`            | 0.104 s | 0.107 s |
| `peg`                | 0.046 s | 0.048 s |
| `chan`               | 0.046 s | 0.047 s |
| chan, 500,000 values | 0.113 s | 0.117 s |
| startup (`print`)    | 33 ms   | 34 ms   |
| executable size      | 3.21 MB | 3.33 MB |
| compile one program  | 3.3 s   | 1.1 s   |

## Native C modules (prototype)

`(import ./x)` (also `:as`/`:prefix`, and `../x`, `/abs/x`) loads `x.so` (`x.dll` on Windows,
untested) when it exists at build time and `x.janet` does not. The module is an ordinary Janet
native module built against `janet.h` with `JANET_MODULE_ENTRY`. A janetc program has no Janet
VM, so the module links against janetc-cmod, a C shim (`lib/cmod/janetc-cmod.c`). The shim
implements part of Janet's C API over real nanboxed Janet values, and `lib/janet/cmod.sls`
converts values when they cross between Chez and C. A program that imports a native module
links that library and gets the shim's path baked in. The driver builds the shim with `cc`
(or `$CC`) into the cache the first time it is needed; `$JANETC_CMOD_SHIM` overrides the path
at run time. Programs without a native import are not changed: their generated code and their
linked libraries are the same as before. The module is loaded when the import runs, like
`native` (`dlopen`, `_janet_mod_config` checked against Janet 1.43 with the same rule and
message as `janet_native`, then `_janet_init`). Its names are bound under the prefix as for a
module required at run time.

What works:
- Values crossing the boundary in both directions: numbers, strings, symbols, keywords, nil,
  booleans, tuples, arrays, tables, structs and buffers (nested, also shared or cyclic), C
  functions, Janet functions and abstract values the module made. A C function returned by the
  module becomes a callable function, and it converts back to the same C pointer when passed to
  C again.
- Arrays, tables and buffers are copied in and copied back: for a call, each one passed (directly
  or inside another value) gets a C copy, and after the call returns, or panics, the caller's
  value takes the copy's contents, so `janet_array_push`, `janet_table_put`,
  `janet_buffer_push_*` and direct writes to `data`/`count` are visible to the caller. A Chez
  value reached several ways is one C value within a call (`same?` style pointer checks hold),
  and a result that is a passed-in container is the caller's own value. A container the module
  makes and returns becomes a new value. Tables and structs have Janet's layout in C too and
  keep it as they cross, so C iterates them in Janet's order (keys hashed by address apart).
  Table and struct prototypes cross both ways (the C
  `proto` field), including a prototype C sets or clears on a passed-in table.
- Abstract values: `janet_abstract` (and `_begin`/`_end`) makes a value that the program sees as
  an abstract value whose `type` is the type's name (`:mymod/counter`), and can pass back to C,
  where `janet_getabstract` and `janet_checkabstract` check its type. Its memory is outside the
  call arena. One that never reaches the program is finalized (the type's `gc`) and freed when
  the call ends. One that does is finalized and freed at a native call after the program drops
  it and the Chez collector notices. The type's methods work as in Janet: `get` (`get`, `in`,
  and method calls such as `(:inc counter)` through a cfunction it returns; without one a
  lookup gives nil), `put` (else "no setter for ..."), `call` (calling the value), `tostring`
  (`string`, `print`, and `<name text>` in `%q`/`describe`), `compare` (`compare`, `<`, `sort`,
  and `=`, between values of one type; other types order by type), `length` and `next`
  (`next`, `keys`, `each`). Each runs like a native call (a panic is a Janet error). `hash`,
  `marshal`, `unmarshal`, `bytes` and `gcmark` are not used, and core abstract types (files,
  int64, ...) cannot be passed.
- Callbacks: a Janet function passed to C is a `JanetFunction` (`janet_getfunction`,
  `janet_optfunction`) that `janet_call` and `janet_pcall` run. The shim enters Chez through a
  locked `foreign-callable`: the arguments are converted, the containers of the calls in
  progress are brought up to date in both directions around the callback (so C sees what the
  function did to them, and the reverse), and every error is caught in Chez and returned, so
  `janet_call` raises it from C (as a panic `try` can catch) and `janet_pcall` returns
  `JANET_SIGNAL_ERROR` with the value; no `longjmp` crosses Chez frames. A callback may call
  native functions again (calls nest, each with its own arena mark). The `JanetFunction`
  lives in the call arena and is valid until the outermost native call returns; it converts
  back to the same Janet function. `janet_pcall`'s fiber argument is set to NULL. The callback
  must return normally: a fiber switch or `yield` across it, or a continuation that leaves
  it, is not supported.
- Registration: `janet_cfuns`, `janet_cfuns_ext`, `janet_cfuns_prefix`,
  `janet_cfuns_ext_prefix`, `janet_def`, `janet_def_sm`. Docstrings and source maps are dropped.
- Construction: the `janet_wrap_*`/`janet_unwrap_*` macros for the types above,
  `janet_wrap_integer`, `janet_string`, `janet_cstring`, `janet_string_begin`/`_end`,
  `janet_symbol`, `janet_csymbol`, `janet_keyword`, `janet_ckeyword` (and their `...v` macros),
  `janet_tuple_begin`/`_end`, `janet_tuple_n`, `janet_string_length`, `janet_tuple_length`,
  `janet_type`, `janet_checktype`, `janet_checktypes`, `janet_truthy`
  `janet_array`, `janet_array_n`, `janet_array_push`, `_pop`, `_peek`, `_ensure`, `_setcount`,
  `janet_buffer`, `janet_buffer_init`, `janet_buffer_push_bytes`, `_string`, `_cstring`, `_u8`,
  `_u16`, `_u32`, `_u64` (little-endian), `janet_buffer_ensure`, `_extra`, `_setcount`,
  `janet_table`, `janet_table_init`, `janet_table_get`, `_rawget`, `_get_ex`, `_put`, `_remove`,
  `_find`, `_clear`, `_clone`, `_merge_table`, `_merge_struct`, `janet_table_to_struct`,
  `janet_struct_begin`/`_put`/`_end`, `janet_struct_get`, `_rawget`, `_get_ex`, `_find`,
  `janet_struct_to_table`, `janet_dictionary_view`, `_get`, `_next`, `janet_hash`,
  `janet_equals` (by content for strings, tuples and structs), `janet_abstract`,
  `janet_abstract_begin`/`_end`, `janet_abstract_head`.
- Arguments: `janet_fixarity`, `janet_arity`, `janet_getnumber`, `janet_getinteger`,
  `janet_getinteger64`, `janet_getnat`, `janet_getsize`, `janet_getboolean`, `janet_getstring`,
  `janet_getkeyword`, `janet_getsymbol`, `janet_getcstring`, `janet_getcbytes`, `janet_gettuple`,
  `janet_getindexed` (tuples and arrays), `janet_getbytes` (also buffers), `janet_getarray`,
  `janet_gettable`, `janet_getstruct`, `janet_getbuffer`, `janet_getdictionary`,
  `janet_getabstract`, `janet_checkabstract`, `janet_opt*` for number, integer, integer64, nat,
  boolean, string, keyword, symbol, tuple, struct, array, table, buffer and cstring,
  `janet_checkint`, `janet_checkint64`, `janet_checksize`, `janet_keyeq`, `janet_streq`,
  `janet_symeq`.
- Errors: `janet_panic`, `janet_panicf`, `janet_panics`, `janet_panicv`, `janet_panic_type`,
  `janet_signalv` (which always raises an error). They raise a Janet error in the caller, with
  capi.c's messages. The `janet_panicf` formats are `%d %i %D %I %x %X %o %u %c %s %S`, the float
  conversions, `%v`, `%V`, `%t` and `%T`. `%v` prints a bracket tuple with parentheses, a buffer
  as `@"..."`, an abstract value as `<name 0x...>`, and arrays, tables and structs as
  `<array 0x...>` and so on, as Janet does.

What does not work: fibers, pointers and core abstract types, in either direction (passing one
raises "cannot pass a value of type ..."). `janet_dyn`, `janet_mcall`, `janet_continue` and the
fiber API do not work, nor do the GC API, `janet_gcroot`, the event loop, marshalling, or any other function of the C API. Such a
module fails to load with an undefined symbol error from `dlopen`. Values the module makes during a call
(other than abstract values) are freed after the call returns, and the C copies of passed
containers are too, so a module must not keep them in static variables between calls; an
abstract value it keeps is valid only while the program holds it. Values made in
`_janet_init` live for the whole process. Also unsupported: importing a native module from runtime `eval` or `require` without a build-time native import
in the same program, a bare-name native import found on the syspath (only the first syspath
directory is checked), and the `JANET_NO_NANBOX` and 32-bit layouts. A module must be built
against the vendored 1.43 headers, or another 1.43 build with the default configuration, as with
real Janet. `test/run.sh` builds `test/cmod/mymod.c` with `cc`, then checks
`test/cmod/main.janet` as a `.so` and as an executable. It skips that check when no C compiler
is available. The check has run on Linux x86-64 only.

## Known limitations

- Because the program is compiled ahead of time, these stay different from Janet around `eval` and
  macros. Macros run, and print, while the program is built, except those in forms that run from
  their source; what they read from outside (files, environment variables, the clock) is that of
  the build, and a build may run a macro more than once. An error
  in a form after an `eval` that does not depend on a name the build does not know is
  reported by a build, though the `eval` might have defined a name so that Janet would accept the form;
  one that depends on such a name is reported when the program gets there, so a build of that program succeeds.
  Forms run from their source are interpreted, as evaluated code is, and so slower. A
  definition's `:deprecated` that `setdyn` adds later without a new value gives no warning.
- `import` finds files as `module/find` does with boot.janet's `module/paths` (see "Modules" for
  what changing them does): `./x` and `../x` against the importing file, `/x` as given, `@name/x`
  under the dynamic binding `name`, and a bare name under `JANET_PATH` or `/usr/local/lib/janet`,
  not beside the importing file. A native (C) module `x.so` is imported when no `x.janet`
  exists; only a small part of Janet's C API is available to it (see "Native C modules").
  Private definitions (`def-`, `defn-`, ...) are usable inside their module and invisible to importers.
  A module that cannot be found at build time (one `bundle/install` adds later, or one the program
  writes) is loaded when the import runs. Its functions and vars can be used, but
  its macros cannot: compiled code calls such a macro as a function. (`eval` of a quoted form
  expands it.) That a program changes `module/paths` or its like is seen in its text; code it only
  reads at run time is not, and a static import does not notice what that code changed. A module
  whose top-level form signals through a function of another module is not known to end early
  when the import is static. `require`, `module/value` and the boot.janet bundle tools
  (`bundle/install`, `uninstall`, `reinstall`, `replace`, `list`, `topolist`, `prune`, `manifest`,
  `installed?`, `whois`, `add`, `add-file`, `add-directory`, `add-bin`, `add-manpage`,
  `update-all`) are available. Top-level `var`s of a module loaded at run time are exported as
  Janet's `@{:ref @[value]}` entries, so importers read the module's current value and
  `(set prefix/name v)` writes the module's own variable; `var-` and `def-` there carry
  `:private` and are not exported. (In a module found at build time, importer and module
  share one compiled variable, with the same effect.)
- Fibers follow Janet's signal model: error, debug (`(debug x)` leaves the fiber `:debug` and resumable), yield and user0-9, the masks `:a :d :e :t :u :y
  :w :r :0-:9`, `signal`, `cancel`, `fiber/current` and `fiber/root`. A signal the fiber does not
  block propagates through the resumer's fiber, and resuming that fiber resumes the child.
  Environments follow `fiber.c`: `:i` shares the creator's table, `:p` gets a child table, and
  otherwise a fiber has none; `dyn`, `setdyn`, `fiber/getenv`, `fiber/setenv`.
- The program runs as the root task of an event loop (one per thread, as in Janet): `ev/go`,
  `ev/call`, `ev/spawn`, `ev/sleep`, `ev/chan`, `ev/give`, `ev/take`, `ev/chan-close`, `ev/count`,
  `ev/capacity`, `ev/full`, `ev/select`, `ev/cancel`, `ev/gather`, `ev/go-gather`. A waiting task
  emits the await signal (its status is `:suspended`), which passes through nested fibers to the scheduler. As in
  `ev.c`, a task left waiting on a channel keeps the program running forever. Tasks get Janet's
  `:t` mask and a child environment; an uncaught task error is printed and the loop goes
  on unless the task has a supervisor channel (`ev/go`'s third argument, inherited by child
  tasks), which receives `[status fiber task-id]` as in `ev.c`. `ev/gather` and `ev/go-gather`
  are boot.janet's: when one task fails, the others are cancelled ("sibling canceled") and the
  error propagates. As in `ev.c`, scheduling a task supersedes its earlier pending wakeups, and
  a pending cancel wins over later ones. A task that yields stays suspended (`:pending`) and, as
  in Janet, keeps the program from ending; its supervisor gets `[:yield fiber task-id]`.
  `ev/deadline` cancels with "deadline expired"; with
  its interrupt argument a busy task is stopped too: Chez's timer interrupt (armed only while
  such a deadline is pending) raises the error in the running fiber of the task to cancel.
  Expired deadlines whose fiber has finished do not keep the loop alive. Also `ev/rselect`; a
  waiting `ev/select` sits on every channel it names. Channels have Janet's methods
  (`:select :rselect :count :take :give :capacity :full :close`). Reading a process pipe
  (`ev/read`, `ev/chunk`, `:read`) and `os/proc-wait` suspend only the current task: when no task
  is ready, the loop polls the waiting ones every millisecond (or sooner for a due timer).
  `os/open` (flags `:r :w :c :e :t :a`, POSIX `:x :C :N`, Windows `:V`; mode as for `os/chmod`,
  ignored on Windows) gives a `core/stream` over a file for `ev/read`, `ev/chunk`, `ev/write`,
  `ev/close` and the stream methods; reads of a regular file are always ready, so they return at
  once. `os/pipe` gives `[reader writer]` streams over pipe(2) (CreatePipe on Windows); their
  descriptors are blocking, which is what `:R`/`:W` request (the loop polls readiness). `file/` I/O still blocks the loop. A stream opened with `:N`/`:V` or without `:r`/`:w`
  holds no descriptor.
- `array/weak`, `table/weak`, `table/weak-keys` and `table/weak-values` make weak containers.
  Weak keys are dropped by every Chez collection; weak values and weak array slots are weakened
  only by `gccollect`, which turns a dead array slot into nil and removes a table entry whose
  value died, as Janet's sweep does. Their order is that of an ordinary table. Strings, tuples, structs and boxed integers are found by
  value in a table with weak keys too. Numbers, nil, booleans and symbols are never collected.
- `parser/new` and the rest of `parser/*` (`consume`, `byte`, `eof`, `insert`, `produce` with
  its wrap flag, `has-more`, `status`, `error`, `flush`, `where`, `clone`, `state` with
  `:frames`/`:delimiters`) port `parse.c`'s byte-driven state machine, with its error messages,
  line/column tracking and UTF-8 checks of symbols and keywords; a `core/parser` also answers
  the matching methods (`(:consume p s)`). Produced tuples carry
  their line and column (see `tuple/sourcemap`). `parse` and `parse-all` still use the one-shot reader.
- `filewatch/new`, `filewatch/add`, `filewatch/remove`, `filewatch/listen` and
  `filewatch/unlisten` follow `filewatch.c`'s three backends, each with its own flag names and
  event types; events are structs given to the channel by a task on janetc's poller. Linux
  (inotify): `:type :file-name :dir-name :wd :wd-path :cookie`, polling the non-blocking
  inotify descriptor. macOS, FreeBSD, OpenBSD (kqueue): each path is opened and registered
  as `EVFILT_VNODE`, one event per `NOTE_*` bit with the same keys; the optional flags follow
  the host's `<sys/event.h>` (`:funlock` on macOS; `:open :close :close-write :read` on
  FreeBSD; `:truncate` on OpenBSD). Windows (ReadDirectoryChangesW, overlapped, polled with
  `GetOverlappedResult`): `FILE_NOTIFY_CHANGE_*` flags plus `:recursive`, events
  `:type :file-name :dir-name` with `:added :removed :modified :renamed-old :renamed-new`.
  The kqueue and Windows backends are written from the C headers' layouts but not yet run, so
  test/run.sh still runs the filewatch tests on Linux only. NetBSD (whose `struct kevent`
  differs) raises "filewatch not supported on this platform".
- `quit` ends the program after the top-level form it runs in, and `main` still runs if a form
  before that defined it, as in Janet; the check between forms is compiled only into programs
  that name `quit` or set `:exit`.
- `marshal` (with the reverse-lookup table, output buffer and no-cycles arguments), `unmarshal`
  (with a lookup table), `env-lookup`, `make-image` and `load-image` follow `marsh.c` and write
  Janet's byte format: lead bytes, the 1/2/5-byte integer encoding, reals as 8 little-endian
  bytes on every platform, tuple bracket flags, table and struct prototypes, and back-references
  numbered as Janet numbers them, so plain data (nil, booleans, numbers, strings, symbols,
  keywords, buffers, arrays, tuples, tables, structs, cycles and shared values) and channels
  (`core/channel`, threaded or not), weak arrays and tables (with their weak lead bytes) and `int/s64`/`int/u64` boxes pass between janetc and Janet in both directions, with the same bytes (some
  flags and positions of a closure's funcdef can differ). `make-image-dict` and `load-image-dict`
  are the core registry, as Janet builds them from its root environment: every function the
  runtime provides and every public prelude (boot.janet) function the program uses, and
  `root-env`, under its Janet name, so `(marshal identity make-image-dict)` writes Janet's bytes (`LB_REGISTRY` and
  the name) and `make-image`/`load-image` carry core functions. Without a registry, a function
  in the core registry is written as a janetc record (the function lead byte, a 255 byte that
  Janet's reader rejects, then the name) that janetc's `unmarshal` resolves by name, so a peg
  holding `identity` or `=` marshals and unmarshals here. Closures marshal as Janet bytecode
  (`LB_FUNCTION`: env count, then the funcdef with flags, slotcount, arities, constants, symbol
  map, bytecode, environments, nested funcdefs, source map and closure bitset, then each
  `LB_FUNCENV` with its values; `LB_FUNCDEF_REF`/`LB_FUNCENV_REF` for repeats), so they load in
  another janetc program or in Janet and run there. A program that calls `marshal` (or
  `make-image`) records each function's source form (as for `disasm`, and only in such
  programs: others generate the same code as before), with its macros expanded, and the
  definitions its global names had when it was compiled: as in Janet, a function keeps the
  definitions it was compiled with when a later `def`, `defn` or `eval` defines a name again, and
  a var is the array it was compiled with. marshal compiles the form with the port of
  Janet's compiler (`lib/janetc/bytecode.sls`). A nested closure also records the enclosing
  locals it refers to, with a token for the call of the function that owns them: its funcdef's
  upvalue symbol map names the slot of each environment to fill, and closures from one call
  share one funcenv within a marshal, as Janet's env dedup does. A bytecode function (from `asm` or
  `unmarshal`) writes its own funcdef and environments. `unmarshal` reads `LB_FUNCTION`,
  `LB_FUNCDEF` and `LB_FUNCENV` as `marsh.c` does (env count check, references to an unfinished
  funcdef rejected, `janet_verify`'s checks) and returns a function run by the bytecode
  interpreter. Unmarshalled closures copy the captured values, as in Janet.
  Fibers marshal as `LB_FIBER` (`marsh.c` `marshal_one_fiber`: flags with signal mask and
  status, frame, stack start/top/max, each frame innermost first with its flags, previous
  frame, pc, function, on-stack environment and slots, then the fiber's environment table and
  last value) wherever Janet's stack layout can be described honestly: a finished fiber (dead,
  error, user0-4) has no frames; a new fiber has one entrance frame whose function is written
  as bytecode (so a new fiber of a native closure with a recorded source form travels too);
  a fiber suspended in a signal while running bytecode functions (from `asm` or `unmarshal`)
  writes its interpreter frames: the interpreter keeps, per fiber, each activation's slots and
  the pc of the call or signal it waits in (only bytecode functions pay for this). Closures over
  a suspended frame's slots write Janet's on-stack environment (offset into the fiber), so they
  stay shared with the frame after `unmarshal`. `unmarshal` checks the stack layout as
  `unmarshal_one_fiber` does and returns a fiber that, when resumed, stores the value in the
  innermost frame's destination slot and continues each frame from its pc, in this or another
  process. A fiber suspended in natively compiled code (any fiber whose function is a native
  closure once it has started, or whose bytecode frames sit above or below native frames), an
  alive fiber (Janet refuses these) and a fiber with a child are not describable as bytecode
  frames; those, closures without a recorded source form (from `eval`, or over locals of a
  top-level `do`/`let` that Janet would keep in the top-level thunk's frame) still marshal by
  identity within the running
  program: the value is kept in a weak table under a fresh id. A function is written as the
  function lead byte, its Janet env count (fixed at lowering time), a 254 byte, a per-process
  token, the id and the count again; a fiber as the fiber lead byte, Janet's flags word (signal
  mask and status) and frame, then the 254 byte, token and id. `unmarshal`
  returns the same object while it is alive; bytes written by another process fail to
  unmarshal with a message saying why. `JANETC_MARSHAL_TRACE=1` reports each closure or fiber
  that falls back to identity and the reason. Under the opt-in switch `(setdyn :janetc-interpret-fibers true)`,
  `fiber/new` of a recorded closure runs on the interpreter, so a suspended fiber has frames to
  write; see "Interpreted fibers" below.)
  A `core/peg` is written as Janet writes it: the bytecode length, constant count,
  Janet PEG bytecode (from a port of `peg.c`'s compiler) and constants. `unmarshal` checks the
  bytecode as `peg_unmarshal` does and rebuilds a pattern from it (one grammar rule per
  instruction, tags as `:tagN`), so pegs pass between janetc and Janet in both directions.
- `sandbox` takes every capability of `corelib.c` (`:all :asm :chroot :compile :env :exit :ffi
  :ffi-define :ffi-jit :ffi-use :fs :fs-read :fs-temp :fs-write :hrtime :locale :modules :net
  :net-connect :net-listen :sandbox :signal :subprocess :threads :unmarshal`); flags only
  accumulate, and threads started later share them. Each function janetc implements that Janet
  checks with `janet_sandbox_assert` raises "operation forbidden by sandbox" when its capability
  is denied: `os/getenv`, `os/setenv`, `os/environ` (:env), `os/clock` (:hrtime), `os/exit`,
  `os/execute`, `os/spawn`, `os/posix-exec`, `os/shell`, `os/getpid` (:subprocess), `file/open`
  and `spit` by mode as io.c's checkflags, `slurp`, `file/temp`, `os/open` by flags, `os/pipe`,
  `os/mkdir`, `os/rm`, `os/rmdir`, `os/rename`, `os/touch`, `os/chmod`, `os/cd`, `os/dir`,
  `os/stat`, `os/lstat`, `os/realpath` (the :fs flags), `os/sigaction` (:signal), `net/address`, `net/connect`,
  `net/socket`, `net/listen` and `net/server` (:net-connect, :net-listen), `ev/thread`
  (:threads) and `unmarshal` (:unmarshal). `asm`/`disasm` check :asm.
  `compile` and `eval` check :compile (what the program itself was compiled from is not affected),
  `native` :modules, `os/setlocale` :locale and `os/posix-chroot` :chroot. The :ffi capabilities
  are accepted and have nothing to guard.
- Threads (needs a threaded Chez build): `ev/thread` (flags `:n` and `:t`; `:a` and `:c` are
  accepted and ignored), `ev/do-thread`, `ev/spawn-thread`, `ev/thread-chan`. Each thread runs
  its own event loop, whose state lives in Chez virtual registers 0-10, so task switches cost
  what they did before. Where Janet marshals, the value passed to the thread and every value
  given to a thread channel is deep-copied (arrays, tables with their prototypes, buffers,
  tuples, structs); functions, fibers and other abstract values are shared, not copied, so
  state a thread function closes over (including top-level `var`s) is shared between threads
  and must not be mutated from both. A file closed in a thread other than the one that opened
  it is flushed and closed for that thread only, as Janet's per-thread `dup` of the
  descriptor behaves. A thread's supervisor gets `[status last-value task-id]`. Sending a plain
  `ev/chan` is an error. Thread channels
  support `ev/give`, `ev/take`, `ev/count`, `ev/capacity`, `ev/full`, `ev/chan-close` and
  `ev/select` (also mixed with plain channels: it waits in the plain channels' queues and polls
  the thread channels); a task waiting on one polls
  every millisecond, so each hand-off across threads can take up to 1 ms. A thread's
  supervisor must be a thread channel. Each thread has its own stdout and stderr ports, flushed
  before it gives to or takes from a thread channel and when it ends, so output follows the
  order the threads' messages impose. Locks (`ev/lock`, `ev/rwlock`) are shared between
  threads: a task waiting for a lock held by another thread polls for it. A thread can take an
  `ev/lock` it holds again; an `ev/rwlock` it holds for writing is an error (Janet would block
  the thread forever).
- Sockets, TCP and UDP, on Linux, macOS and Windows (Winsock), and Unix domain sockets
  (`:unix` as the host, stream or datagram) on Linux and macOS: `net/connect`, `net/listen`,
  `net/server` (with a handler, run per connection by `net/accept-loop`, started before
  `net/server` returns), `net/socket` (an unbound socket; `:ipv4` or `:ipv6`), `net/accept`,
  `net/read`, `net/chunk`, `net/write`, `net/close`, `net/address` (also `:unix`, with a
  leading `@` for a Linux abstract name, cut to fit `sun_path`), `net/address-unpack`,
  `net/localname`, `net/peername`, `net/recv-from`, `net/send-to`, `net/shutdown`,
  `net/flush`, `net/setsockopt` (all of Janet's options: `:so-broadcast`, `:so-reuseaddr`,
  `:so-keepalive`, `:ip-multicast-ttl`, `:ip-add-membership`, `:ip-drop-membership`,
  `:ipv6-join-group`, `:ipv6-leave-group`, `:ipv6-multicast-hops`, `:ipv6-unicast-hops`),
  and the stream methods.
  Sockets are driven with recv/send through the FFI. Reads and accepts suspend only the current
  task and take Janet's optional timeout (as do `ev/read` and `ev/chunk` on pipes); writes
  block and ignore a timeout. Not implemented: Unix domain sockets on Windows (Janet has none there either).
  Socket errors carry Janet's text: `janet_ev_lasterr` is `strerror(errno)` (FormatMessage on
  Windows), as in `setsockopt(:so-broadcast): Bad file descriptor`, `could not connect socket: ...`,
  `could not listen on file descriptor: ...`; a server that binds no address raises
  `could not bind to any sockets`. Connects are blocking here, so a refused connect raises
  `could not connect socket: Connection refused` where Janet's non-blocking connect may report
  the bare `Connection refused` from its event loop. `file/open` with the `n` flag raises
  `failed to open file <path>: <strerror>`; the cause is read from Chez's open condition
  (missing, permission, exists), so other causes give Chez's message.
- 64-bit integers (`inttypes.c`): `int/s64`, `int/u64`, `int/to-number`, `int/to-bytes`, the
  reader literals `-258:s`, `0xff:u` (and `:n`), printing (`string` gives the digits, `%q`
  `<core/s64 N>`, `%j` the literal), and the methods `+ - * / % div mod & | ^ ~ << >>`
  (with their `r` forms) and `compare`, which `+`, `bor`, `mod`, `compare` and the rest
  dispatch to as Janet's VM does (`janet_binop_call`; tables and structs with such methods
  work the same way). Arithmetic wraps to 64 bits; `>>` is logical for both types, as the C
  code's casts make it. Two platform-dependent points are fixed here: shift counts are taken
  modulo 64 (C leaves 64 and above undefined; x86-64 and arm64 do this), and in the primitive
  order (`<`, `cmp`, `sort`) every `core/u64` comes before every `core/s64` (Janet orders the
  two by the address of their type, which comes out so in the Linux build these notes compare with). Boxes are values: `=`, `hash` and table keys compare type and
  value. PEG `int`/`uint` captures wider than 6 bytes give boxes. `marshal` writes them as
  `inttypes.c` does (LB_ABSTRACT, the symbol `core/s64` or `core/u64`, then the 64-bit value in
  marsh.c's push64 form), equal boxes sharing one reference, and `unmarshal` reads them back.
- The library is a core subset (see the runtime exports). PEG: `peg/compile`, `peg/match`,
  `peg/find`, `peg/find-all`, `peg/replace`, `peg/replace-all` with Janet's operators, grammars,
  built-in classes (`:d :a :w :s :h`, their complements, `+` and `*` forms), captures, tags,
  `backref`/`backmatch`, `cmt`, `cms`, `number`, `lenprefix`, `error`, `sub`, `split`, `til`,
  `nth`, `only-tags`, `unref`, `uint`/`int`/`uint-be`/`int-be` and `debug`/`??` (printing to `(dyn :err)`), buffer literals, the peg methods (`(:match peg text)` and the others), and the input buffer pinned against growth during a match (semantics from `peg.c`: the find
and replace functions try a match at each start before the end of the text, take a start and
extra arguments, and replace copies the text before the start; as there, a tuple whose head is a symbol or an integer is an operator form whatever its brackets). Files: `slurp`, `spit`, `file/open`, `file/read`, `file/write`, `file/flush`,
  `file/close`. OS: `os/getenv`, `os/setenv`, `os/time`, `os/clock`, `os/exit`, `os/cwd`,
  `os/mkdir`, `os/rm`, `os/rename`, `os/dir`, `os/which`, `os/environ`, `os/shell` (C `system`
  `nth`, `only-tags`, `unref` and `uint`/`int`/`uint-be`/`int-be` (semantics from `peg.c`). Files: `slurp`, `spit`, `file/open`, `file/read`, `file/write`, `file/flush`,
  `file/close`. OS: `os/getenv`, `os/setenv`, `os/time`, `os/clock` (sources `:realtime`,
  `:monotonic`, `:cputime`; outputs `:double`, `:int`, `:tuple`), `os/exit`, `os/cwd`,
  `os/mkdir`, `os/rm`, `os/rmdir`, `os/rename`, `os/dir`, `os/which` (with an optional test
  keyword), `os/lstat`, `os/strftime` (the C-locale C89 conversions), `os/cryptorand`
  (`/dev/urandom`, `RtlGenRandom` on Windows), `os/perm-int`, `os/perm-string`, `os/environ`, `os/isatty`, `os/shell` (C `system`
  status, as Janet) and `os/execute` (flags `:e :p :x`; `:in`/`:out`/`:err` may be files, passed
  through temporary files; arguments are quoted for the system shell); also `eprint`, `eprin`,
  `eprintf`, `scan-number`, `keyword`, `symbol`. On POSIX, `os/spawn` and `os/execute` start
  the program directly with `posix_spawn` (`posix_spawnp` with `:p`) through Chez's foreign
  interface; streams not piped are inherited, files and streams are passed by descriptor, and
  exit codes come from `waitpid` (128 + the signal when killed). On Windows they start it with
  `CreateProcess` (arguments quoted by the C runtime's rules; `:p` searches `PATH`): streams not
  piped are inherited, files are passed by handle, pipes are anonymous pipes read through custom
  ports, `:e` with a table passes it as an ANSI `lpEnvironment` block (as `os.c`), and the exit code comes from `GetExitCodeProcess`. `:in`, `:out` and `:err` may be `:pipe`, giving a `core/stream` with `:read`,
  `:chunk`, `:write` and `:close` (also `ev/read`, `ev/chunk`, `ev/write`, `ev/close`), and
  `os/proc-wait`, `os/proc-kill`, `os/proc-close` and the fields `:pid` and `:return-code`
  follow `os.c`, but a process started with a file has no field for it (Janet gives a stream over a
  duplicate), and on Windows a stream is not passed to a process: it is inherited there instead. Networking (`net/`) is described above. Native C modules work only
  within the subset described under "Native C modules".
- The standard library has two layers. The runtime holds what Janet writes in C (including
  `math/`, `array/`, `buffer/`, `table/`, `slice`, `cmp`, `next`, `hash`). `lib/janet/prelude.janet`
  ports about 110 functions and macros of `boot.janet` (`take`/`drop`, `find`, `some`, `mapcat`,
  `frequencies`, `group-by`, `get-in`/`put-in`/`update-in`, `merge`, `deep=`, `freeze`, `thaw` (which flattens table and
  struct prototypes, as `struct/proto-flatten` does; `walk` keeps a non-empty bracket tuple's
  brackets and source map),
  `if-let`, `when-let`, `assert`, `assertf`, `protect`, `defer`, `with-syms`, `with-dyns`,
  `with-vars`, `with-env`, `when-with`/`if-with`, `delay`, `chr`, `any?`, polymorphic `compare`
  and `compare<` and friends, `ev/with-deadline`, `-?>`, ...). `comptime`, `compif`
  and `compwhen` evaluate their form at compile time, so the form may use only what a macro
  body may. The compiler splices in
  only the definitions a program (or a module it imports) mentions; a program's own definition
  of a name does not change the prelude's (see Core names above).
- `doc`, `doc*`, `doc-of` and `doc-format` are boot.janet's; runtime builtins carry no
  docstrings, so `doc` of one prints "no documentation found". `module/paths`, `module/find`,
  `module/add-paths`, `module/add-file-extension`, `module/add-syspath`, `module/cache`,
  `module/loading` and `module/loaders` are boot.janet's too, and `import` and `require` use them
  (see "Modules"); `(native path)`, the `:native` loader, works only in a program that imports a
  native module at build time. `ev/to-file` shares the stream's ports instead of
  duplicating its descriptor, so closing the file closes the stream. `debug/arg-stack` is always
  empty (janetc fibers have no value stack). `debug/lineage` follows the fibers `resume` has
  entered, below the root task.
- Collection builtins follow `array.c`, `buffer.c`, `tuple.c` and `struct.c`, including `array/join`,
  `buffer/blit`, `buffer/push-at`, `buffer/format-at`, `buffer/from-bytes`, `tuple/join`, `tuple/type`,
  `struct/with-proto`, `struct/getproto`, `getproto`, `keyword/slice` and `symbol/slice`. `put` past a
  buffer's end grows it with zeros, and `in` (unlike `get`) errors on an index out of range. A bracket
  tuple never equals a paren tuple, and a quoted paren form equals the same tuple built by `tuple`.
  Tuples the reader (and `parse`) builds carry their line and column, and a quoted tuple keeps
  them, so `tuple/sourcemap` (and `->`/`->>` expansions via `keep-syntax`) report them; other
  tuples give `(-1 -1)` until `tuple/setmap` sets one.
  `root-env` has an entry for each of Janet's core names (but `ffi/*` functions janetc lacks), with
  `:value` and `:macro` or `:dyn`, and without the docstrings and source positions of Janet's. An
  entry is made when it is first asked for, and all when the table is walked. It can be read and
  written, but compiled code resolves names at compile time, so storing into it defines nothing
  for that; `eval` sees it.
- `(:m obj & args)` is a method call, as in Janet's VM: it calls `(get obj :m)` with `obj` and
  `args`, so `(:area rect)` works through table prototypes, and `(:a {:a 1})` is nil (Janet calls
  `1` as a method, which indexes `{:a 1}` by `1`).
- Strings are byte strings, as in Janet: each byte is one Chez character (U+0000-U+00FF) and the
  program's ports use Latin-1, so `"\xff"` is one byte, UTF-8 text passes through unchanged, and
  `length` and indexing are constant time. Paths, environment variables and commands are
  converted to and from UTF-8 at the OS boundary, so bytes there that are not UTF-8 become U+FFFD,
  and one that holds a NUL is an error, as in Janet. `string/` has `join`, `format`, `slice`, `find`, `find-all`, `has-prefix?`,
  `has-suffix?`, `split`, `replace`, `replace-all`, `ascii-upper`, `ascii-lower`, `trim`,
  `triml`, `trimr`, `repeat`, `reverse`, `bytes` and `from-bytes`, all on UTF-8 bytes as in Janet.
- Number printing follows Janet's `pp.c`: zero prints as `0`, integral values within ±2^53 print as integers,
  and everything else prints in C's `%.15g` form, e.g. `3.6028797018964e+16`. This matched glibc's
  `printf` exactly on 199,786 random doubles. A NaN prints with its sign bit as glibc's `printf`
  does, in `print` and in `string/format`'s `%f`/`%g`/`%e`: `math/nan` (C's `NAN`) is `nan`, and
  x86's default NaN from `(/ 0 0)` is `-nan`; on macOS, whose libc ignores the sign, every NaN is `nan`. Literals `-0`, `-0.0` and `-0x0` read as negative
  zero (`(/ 1 -0.0)` is `-inf`, `%f` gives `-0.000000`), though zero still prints as `0`. `(- 0)`,
  `(/ 0 -5)` and `(div 0 -5)` give negative zero as in Janet, as do `math/floor` and its kin on
  small negative values, and a zero product with a negative factor such as `(* 0 -5)`.
- On macOS the `janetc-macos` workflow runs the golden tests on hosted Apple Silicon (`macos-15`) and
  Intel (`macos-15-intel`) Macs with Homebrew Chez Scheme, as `.so` and as a standalone executable.
- On Windows the `janetc-windows` workflow builds Chez Scheme 10.3.0 from source with MSYS2 UCRT64
  and runs the same tests; the `.exe` depends only on Windows system DLLs.
- Printed addresses (`<array 0x...>`) stay fixed for an object's life and are distinct among live
  objects. On Chez 10 they are the address of an immobile identity cell (`box-immobile`) collected
  with the object; on 9.5 the object's own address at first print. `test/address-check.ss` checks this.
- Value rendering follows Janet's `pp.c`. `print`/`string` show nil as empty and reference types as
  `<array 0x...>`. `describe` (and `%v`) quotes strings and keywords, but also keeps reference
  types opaque. `%p`/`%m` are a port of `janet_pretty_one`: they print over several lines and fold
  a collection back onto one line when it fits (width = columns, precision = depth). `%q`/`%n` and
  `pp` print on one line. All of them use Janet's key order, its truncation limits (160 items,
  30 entries), its string escapes, `<cycle N>`, and the `_name` of a table's prototype. A quoted
  `'[...]` or `tuple/brackets` keeps its brackets; tuples built at run time print with parentheses,
  as in Janet.
- `string/format` follows `janet_buffer_format`: flags `-+ #0`, width and precision (two digits
  each) for `%c %d %i %x %X %o %u %a %A %e %E %f %g %G %s`, computed exactly with C's rounding; also
  `%t`, `%V`, `%j` (fails on values that do not read back, such as abstract types) and the
  pretty directives. `%a`/`%A` give glibc's hex floats (subnormals as `0x0.…p-1022`, ties
  rounded to even, `inf`/`nan`). `print`, `prin`, `printf`, `prinf`, `eprint`,
  `eprin`, `eprintf`, `eprinf` and `pp` write to `(dyn :out)`/`(dyn :err)` when it is a buffer,
  function or file; `xprint`, `xprin`, `xprintf` and `xprinf` take the destination explicitly.
  A destination function is called as Janet's `janet_call` calls it: an await in it (such as
  `ev/sleep`) fails with "nil coerced from await to error", `ev/give`, `ev/take` and `ev/select`
  fail with "cannot give to channel inside janet_call" and so on, and a yield from the calling
  fiber fails with "<value> coerced from yield to error"; fibers it resumes may still yield to it.
  `pp` uses `(dyn :pretty-format "%q")`, which the janet command and a compiled program set to `%.20q`.
- The `poc` and `features` golden tests, including the pretty-printer section, match Janet 1.43.1 (built from
  source) line for line. `strings`, `posix` and `bytes` also match Janet 1.43.1 exactly. `stdlib` (fibers, PEG,
  files, OS, the event loop) matched up to two differences, both fixed since: `peg/find-all`
  counts overlapping matches, and `file/write` rejects numbers; its last lines (after that
  error stopped Janet) have not been re-run against Janet. `posix`, `netunix` and `cliflags` (its expected output has POSIX paths, the `:` `JANET_PATH` separator and POSIX file modes) are skipped on Windows.

- `(put ds k v)` with a literal `k` from -128 to -1 uses the key `k`. Janet 1.43.1 compiles it to an
  instruction with an unsigned byte, so it stores under `k + 256` (`(put @{} -1 2)` is `@{255 2}`).

## Interpreted fibers (`:janetc-interpret-fibers`)

A program with `(setdyn :janetc-interpret-fibers true)` among its top-level forms (detected at
compile time; the form itself also sets the dynamic binding) is compiled so that its fibers
can be marshalled while suspended (`LB_FIBER`) with Janet's sharing semantics:

- Every local `var` of the user code (and every name a `def`/`var` in expression position
  declares) lives in an explicit cell (`jcell`). Closures' captures record the cell itself, so
  the funcenv the interpreter builds for a closure holds the cell in that slot: the
  interpreter's `LDUPVALUE`/`SETUPVALUE` read and write through it, and native code sees the
  fiber's writes and the fiber sees native writes. All locals are cells, not only those both
  assigned and captured: a superset, so sound, and paid only by such programs.
- Top-level `var`s are `:ref` arrays in their environment entries (as under runtime eval), so
  native code and the bytecode compiler's global references use the same array.
- Sources and captures are recorded as in programs that marshal, and `fiber/new` of a native
  closure with a recorded, compilable source form makes a bytecode function from it whose
  funcenvs come from the captures; closures of one activation get one funcenv object (by
  activation token), and `marshal` writes that same object for native closures of the same
  activation (with cell slots written as their values), so after `unmarshal` the fiber and
  those closures share their environment as in Janet. test/ifiber shows this across processes.
- Runtime `eval` in such a program lowers the same way: its local vars are jcells and its
  top-level vars `:ref` entries, so closures it creates are interpreted with sharing preserved
  (test/ifiber covers one). `eval` in programs without the switch is unchanged.

Programs without the switch generate the same code as before. Limits: a closure with no
recorded source, or one Janet's compiler rejects, still runs natively (its fiber marshals by
identity while suspended); the interpreted fiber runs slower and reports interpreter frames;
a fiber suspended inside a native callee is still not marshallable (the existing error says
so); `fiber/function` of such a fiber returns the bytecode function; a :ref array of a top-level var is copied by `marshal` (as
Janet copies it without a registry).
