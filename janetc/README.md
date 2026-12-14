# janetc: Janet -> Chez Scheme -> native code

An ahead-of-time compiler, written in Chez Scheme. It reads `.janet` source, lowers it to an
R6RS top-level program, and compiles that program at `optimize-level 3` into native machine code.

```
scheme --script janetc/janetc.ss run       prog.janet             # compile natively, then run
scheme --script janetc/janetc.ss build     prog.janet [-o DIR] [--exe]
scheme --script janetc/janetc.ss --emit-ss prog.janet             # print the generated Scheme
janetc/test/run.sh                                                # golden tests, .so and executable
```

`build` writes `DIR` (default `./prog.build`):

| file         | what it is                                                                                  |
|--------------|---------------------------------------------------------------------------------------------|
| `prog.ss`    | generated R6RS program, `(import (chezscheme) (janet runtime))`                             |
| `prog.so`    | `compile-whole-program` output with the runtime folded in; `scheme --program prog.so`       |
| `prog.boot`  | `--exe`: `make-boot-file` of petite.boot + scheme.boot + the program                        |
| `prog`       | `--exe`: standalone executable. A C launcher embeds the boot file and links `kernel.o`     |

Requires Chez Scheme 9.5+ with `scheme.h` and `kernel.o` (Debian: `chezscheme chezscheme-dev`), plus
`liblz4-dev` and `uuid-dev` for `--exe`. Set `CHEZ_LIB_DIR`, `CC` or `JANETC_LDLIBS` if your layout
differs. The launcher uses `memfd_create`, so `--exe` is Linux-only for now.

## Layout

- `lib/janetc/reader.sls`: the Janet reader. Handles `()`, `[]`, `{}`, `@[]`, `@()`, `@{}`, `"..."`, `` `...` ``,
  `@"..."`, `:keywords`, numbers (`0x`, `16r`, `_`), `true/false/nil`, `#` comments, `' ~ , ;` and `|`.
- `lib/janetc/lower.sls`: lowering from Janet to Scheme, plus compile-time macro expansion.
- `lib/janet/runtime.sls`: the value model and builtins that every compiled program links against.
- `janetc.ss`: the CLI driver and the native build pipeline.

## Value model

| Janet           | Chez                                                                                       |
|-----------------|--------------------------------------------------------------------------------------------|
| `nil`           | `(void)`. `nil` and `false` are the only falsy values                                      |
| number          | Chez number. Integer literals are exact, and `/` gives a flonum when the result is not an integer |
| string / symbol | string / symbol                                                                            |
| `:kw`           | interned `jkw` record                                                                      |
| `[..]` tuple    | vector. A quoted paren form is a list, and the runtime accepts both                        |
| `@[..]`         | `jarray`, a growable vector                                                                |
| `{..}` / `@{..}`| immutable / mutable `equal?` hashtable                                                     |
| `@".."`         | `jbuffer`, a growable bytevector                                                           |
| fiber           | `jfiber`, driven by one-shot `call/1cc` continuations                                      |

## Lowering

- **Names.** Janet `x` becomes `$x`, and compiler temporaries start with `%`. A Janet name can never
  capture a Chez primitive or a temporary.
- **Blocks** are lowered in order. `def`/`var` become nested `let*`, and runs of neighbouring
  `defn` become one `letrec*`, so the functions in a run can call each other. `set` becomes `set!`,
  and `(set (ds k) v)` becomes `put`. The whole file is one block, run by `jmain`. `jmain` prints an
  uncaught error and exits 1.
- **Argument order.** Arguments are evaluated left to right, as in Janet. Chez leaves the order open,
  so the lowerer binds temporaries to enforce it.
- **Arithmetic and comparison.** Binary `+ - * < > <= >= =` get an inline fixnum fast path that falls
  back to the checked generic op.
- **Calls.** A call to a known `defn` or builtin is emitted directly. Any other callee is tested with
  `procedure?`; if it is not a procedure, a table, struct, array, tuple or keyword in call position
  is treated as a lookup.
- **Special forms.** `fn` (with patterns, `&opt`, and `&` rest), `defn`, `def`, `var`, `let`, `do`,
  `if`, `when`, `unless`, `cond`, `case`, `and`, `or`, `while`, `for`, `repeat`, `each`, `eachk`,
  `eachp` (including `each` over a fiber), `try`, `quote`, `quasiquote`, `->`, `->>`, `++`, `--`,
  `+=` and the other compound assignments, `|` short fns, and `;` splice in calls.
- **Macros.** `defmacro` bodies are lowered and `eval`ed at compile time, in an environment holding the
  same runtime library. Top-level `defn`s are evaluated there too, so macros can call them.
- **Fibers.** `resume` saves its continuation as the fiber's caller and jumps in. `yield` saves the
  fiber's continuation and jumps back. An error inside a fiber marks it `:error` and is re-raised
  from `resume`.

## Known gaps (next steps)

- No `break`, `loop`/`seq` comprehensions, `match`, prototypes, or `&keys`/`&named`.
- No module system (`import`). The builtin library is a small core: see the runtime exports.
- Fiber signal masks and `fiber/new` flags are ignored. Errors always propagate through `resume`.
- At `optimize-level 3`, the generated code is unchecked. Runtime helpers validate their own
  arguments, but a misuse that reaches a raw Chez primitive is undefined behaviour.
- Exact integers differ from Janet's doubles above 2^53.
- Reader forms for `{}`, `@[]` and similar are `rd-coll` records. Macros receive them unevaluated.
