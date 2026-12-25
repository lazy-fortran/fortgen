title: Developer guide

# Build and test

```sh
fpm build
fpm test
```

The checks a pull request needs, including CMake, Python and CUDA, are in
[CONTRIBUTING.md](https://github.com/lazy-fortran/fortgen/blob/main/CONTRIBUTING.md).
The native tests need a compiler with `real128`, such as GFortran. CUDA device
tests are opt-in, see
[test/device](https://github.com/lazy-fortran/fortgen/tree/main/test/device).

# Repository

| Path | Contents |
|---|---|
| `src/` | library modules, see the [API reference](|url|/lists/modules.html) |
| `app/` | `fortgen-codegen` and `fortgen-tile` |
| `test/` | tests, `.fgir` fixtures and the generated sources checked in beside them |
| `example/` | programs that write the listings of this site |
| `docs/` | pages of this site |
| `python/` | SymPy frontend |
| `runtime/` | CMake target `fortgen_runtime` with the half-precision codecs alone |

# Layers

| Layer | Owns |
|---|---|
| Frontend (FortSym, the SymPy package, FortAD) | algebra, assumptions, source-language semantics |
| Exact expression IR | exact literals, symbols and domains |
| Kernel IR | numerical computation, dependencies, precision |
| Emitter | target spelling and leaf decoration |
| Compiler | instruction selection, registers, scheduling |
| Caller | loops, data layout, launch geometry, residency |

A transformation lives in the lowest layer that still has the information it
needs. Reassociation and FMA shaping change rounding, so they need an explicit
arithmetic policy and an accuracy check.

Two frontends reach the same emitter:

```text
sympy.Expr ----------------------> kernel IR -> emitter
fortsym expr_t -> FortSym adapter -> kernel IR -> emitter
```

so their common subset can be tested against each other. FortAD uses the text
utilities (`fortgen_buffer`, `fortgen_layout`, `fortgen_banner`) and keeps its
own differentiation IR.

# Kernel programs

[Kernel programs](|url|/page/user/reference/kernel-programs.html) have branches and
loops and pass through layers of their own:

| Module | Step |
|---|---|
| `fortgen_program_parse` | source to nodes |
| `fortgen_program_flatten` | calls inlined, constant loops unrolled, arrays and derived types split into scalars |
| `fortgen_program_optimize` | graph of values, each kept once, needed ones placed in the regions that use them |
| `fortgen_program_emit` | text for lanes or for a device |

`test/program` compares the generated code with the program compiled as Fortran.

# Generated fixtures

The kernels the tests compile are checked in under `test/`, so `fpm test` needs
no generation step. The CMake build regenerates them and compares them with
the checked-in copies. After changing an emitter, regenerate the affected
copies with `fortgen-codegen` or the fixture generator of the CMake build.

# Tests

Compiled tests compare emitted kernels with independent formulas evaluated in
quad precision. Others check serialization, rejection of invalid input, scalar
types and the half-precision codecs over every encoding.

# Documentation

```sh
fo doc
```

builds and runs the programs in `example/` in `build/doc-media`, then runs
[fdoc](https://github.com/lazy-fortran/fdoc) on `src/` and `docs/` into
`build/doc`. Listings on the pages are file includes of what the examples
write to `build/doc-media`, so they cannot go stale. `doc_kernels` stops when
the example in `README.md` differs from the emitter output. Doc comments use
`!!` after and `!>` before the documented entity.
