title: Precision

# Arithmetic precision

The `precision` record of the IR, or `kernel_emit_spec_t%precision` in the
[Fortran API](|url|/page/user/library.html), sets the kinds of the emitted
leaf.

| `precision` | Arguments | Arithmetic | Outputs |
|---|---|---|---|
| `real64` | real64 | real64 | real64 |
| `real32` | real32 | real32 | real32 |
| `mixed` | real32 | real32 | real64 |

The kernel of the [user guide](|url|/page/user/index.html) with `precision real32`:

```fortran
{!build/doc-media/gauss_real32.f90!}
```

```c
{!build/doc-media/gauss_real32.cu!}
```

and with `precision mixed`:

```fortran
{!build/doc-media/gauss_mixed.f90!}
```

Literals keep 17 significant digits and take the kind suffix of the
arithmetic. A graph with a type per node, for example a real32 product with a
real64 correction, uses the [typed scalar IR](|url|/page/user/reference/typed-scalar-ir.html).

# Storage formats

```fortran
source = emit_cpu_precision_variants(ir, spec, ok, message, compute)
```

emits four Fortran variants of one kernel, `NAME_fp64`, `NAME_fp32`,
`NAME_fp16` and `NAME_bf16`. The optional `compute` is `PRECISION_REAL32`
(default) or `PRECISION_REAL64`, the arithmetic of the two half-storage
variants.

| Format | Sign, exponent, significand bits | Unit roundoff \(u\) | Fortran type |
|---|---|---|---|
| fp64 | 1, 11, 52 | \(2^{-53}\) | `real(real64)` |
| fp32 | 1, 8, 23 | \(2^{-24}\) | `real(real32)` |
| fp16 | 1, 5, 10 | \(2^{-11}\) | `integer(int16)` encoding |
| bf16 | 1, 8, 7 | \(2^{-8}\) | `integer(int16)` encoding |

The fp16 variant of the kernel decodes its inputs, computes in real32 and
rounds its outputs to fp16:

```fortran
{!build/doc-media/gauss_fp16.f90!}
```

`fortgen_storage` provides the elemental codecs `pack_fp16`, `unpack_fp16`,
`pack_bf16` and `unpack_bf16`. Packing rounds directly from binary64 to
nearest with ties to even, and keeps signed zero, infinities and quiet NaNs.
A finite value beyond the format's range becomes infinity, so the caller
scales values before storing them in half precision. Half formats are storage
only. All arithmetic is fp32 or fp64.

Generated half-precision sources need only the `fortgen_storage` module. CMake
projects get it alone from the `fortgen_runtime` target (`fortgen::runtime`)
with `SOURCE_SUBDIR runtime`.
