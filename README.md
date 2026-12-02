# fortgen

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24223509.svg)](https://doi.org/10.5281/zenodo.24223509)

fortgen is a small Fortran library and command-line tool for generating
numerical source code. It defines a scalar kernel intermediate representation
(IR), a topologically ordered directed acyclic graph, and emits it as Fortran,
CUDA or Python; it emits the register tiles of dense products as assembly for
x86_64 (AVX2, AVX-512) and aarch64 (NEON). For each kind of kernel and target
it uses the backend that measures fastest ([docs/backends.md](docs/backends.md)).
It also holds the text utilities that code generators in the lazy-fortran
projects share.

Status: under development; the kernel IR v1 format is versioned, other
interfaces may change.

## Features

- Explicit real32/real64 and boolean scalar DAGs for Fortran and CUDA,
  plus unsigned CUDA/Metal digit helpers ([spec/typed-scalar-ir.md](spec/typed-scalar-ir.md)).
- Scalar kernel IR with a versioned text format
  ([spec/kernel-ir-v1.md](spec/kernel-ir-v1.md)).
- Emitters for Fortran and CUDA leaf functions, CUDA batch kernels and Python
  functions, including branch-free relational selections and n-ary extrema.
- CPU precision variants (FP64, FP32, and FP16/BF16 storage) of one kernel.
- Tensor-product cell schedules around a scalar leaf
  ([spec/tensor-kernels.md](spec/tensor-kernels.md)).
- Fixed-degree tensor-product polynomial evaluation with fused partial
  derivatives for Fortran, OpenACC and CUDA
  ([spec/tensor-kernels.md](spec/tensor-kernels.md#horner-polynomial-kernels)).
- Register-tile kernels `acc = A B^T` for GEMM, as assembly for AVX2+FMA,
  AVX-512 and NEON that both the GNU and the LLVM assembler accept, tested by
  running them ([docs/backends.md](docs/backends.md)).
- A bounded exact expression IR, separate from the floating-point kernel IR
  ([spec/expr-ir-v1.md](spec/expr-ir-v1.md)).
- Text utilities: an append buffer with geometric growth, line continuation
  that never splits a token, and provenance banners for generated files.
- An optional Python package that lowers ordinary SymPy expressions to the
  kernel IR ([python/README.md](python/README.md)).

## Build

The native tests need a compiler with `real128` support, such as GFortran.
Library-only CMake builds can disable tests with `FORTGEN_BUILD_TESTING=OFF`.

With fpm:

```sh
fpm build
fpm test
fpm install --prefix ~/.local
```

With CMake, which also regenerates the test fixtures and checks them against
the checked-in copies:

```sh
cmake -S . -B build -DCMAKE_BUILD_TYPE=Release \
  -DCMAKE_Fortran_COMPILER=gfortran
cmake --build build -j
ctest --test-dir build --output-on-failure
```

CUDA is opt-in; device tests require an explicit `CMAKE_CUDA_ARCHITECTURES`.

## Usage

```sh
fortgen-codegen fortran test/reciprocal_kernel.fgir reciprocal.f90
fortgen-codegen fortran-batch|cuda|cuda-batch|metal|python|jax|jax-batch INPUT [OUTPUT]
fortgen-tile x86_64_avx2_fma 8 6 4 0 dgemm_tile dgemm_tile.c
```

The compiled tests compare emitted kernels against independent quad-precision
reference formulas. The `jax` backend emits a `jax.numpy` function with binary64
enabled, which `jax.jit`, `jax.vmap` and `jax.grad` accept; its value test is
skipped where JAX is not installed.

A kernel IR file with a [batch layout](spec/kernel-ir-v1.md#batch-layouts)
groups its arguments and outputs into arrays with one row per point. The
`fortran-batch`, `cuda-batch` and `jax-batch` backends then emit a loop over
the points with the kernel body inside it, one CUDA thread per point, or a
`jax.vmap` of the leaf.

## Modules

| Module | Provides |
|---|---|
| `fortgen_buffer` | `buffer_t`: append-oriented text accumulation |
| `fortgen_layout` | line continuation and indentation |
| `fortgen_batch_layout` | grouped arrays and uniform arguments of a batch kernel |
| `fortgen_banner` | provenance headers for generated files |
| `fortgen_kernel_ir` | scalar computation DAG |
| `fortgen_ir_text` | kernel IR serialisation |
| `fortgen_kernel_emit` | Fortran, CUDA, Metal, Python and JAX emission |
| `fortgen_kernel_target`, `fortgen_precision` | target and precision descriptors |
| `fortgen_precision_emit`, `fortgen_storage` | CPU precision variants and half-precision codecs |
| `fortgen_tensor_emit` | tensor-product schedules |
| `fortgen_horner_emit` | tensor-product Horner evaluation with fused derivatives |
| `fortgen_lagrange_emit` | tensor-product Lagrange interpolation at a point from nodal values, with gradient |
| `fortgen_derivative_set` | which partial derivatives a kernel emits, shared with FortSym |
| `fortgen_expr_ir` | exact expression IR |
| `fortgen_tile_kernel` | register-tile GEMM kernels in assembly |

## Documentation

- [docs/design.md](docs/design.md): motivation, scope and CUDA batch interface
- [docs/precision.md](docs/precision.md): CPU precision families
- [docs/principles.md](docs/principles.md): layer ownership and measurement conventions
- [docs/backends.md](docs/backends.md): which backend for which kernel, with measurements
- [docs/migration.md](docs/migration.md): how FortSym and FortAD use fortgen
- [Status and verification](docs/status.md)
- [User guide](docs/README.md)
- [Open development work](https://github.com/lazy-fortran/fortgen/issues)

## Related projects

- [fortsym](https://github.com/lazy-fortran/fortsym): symbolic frontend that
  lowers expressions to the kernel IR

## Contributing and citation

See [CONTRIBUTING.md](CONTRIBUTING.md) for checks and
[CITATION.cff](CITATION.cff) for citation metadata.

## Licence

MIT, see [LICENSE](LICENSE).

## Citation

Cite fortgen through its Zenodo record,
[doi:10.5281/zenodo.24223509](https://doi.org/10.5281/zenodo.24223509), which
always resolves to the latest release; release 0.2.0 is
[doi:10.5281/zenodo.24223510](https://doi.org/10.5281/zenodo.24223510).
`CITATION.cff` holds the full citation metadata.
