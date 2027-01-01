title: User guide
ordered_subpage: backends.md
                 batch.md
                 precision.md
                 library.md
                 reference

# Kernel IR file

fortgen reads a kernel as a scalar intermediate representation (IR): a list of
nodes in topological order, each an operation on earlier nodes. This file
defines

$$
g(x, s) = \exp\left(-\frac{x^2}{2 s^2}\right), \qquad
dg(x, s) = \frac{\partial g}{\partial x} = -\frac{x}{s^2}\, g .
$$

```text
{!build/doc-media/gauss.fgir!}
```

| Record | Meaning |
|---|---|
| `kernel NAME` | name of the emitted procedure |
| `precision real64` | arithmetic precision: `real64`, `real32` or `mixed`, see [Precision](|url|/page/user/precision.html) |
| `target default` | `default`, `fortran_cpu`, `fortran_openmp_target`, `fortran_openacc`, `cuda`, `metal`, `fortran_openmp_simd` |
| `arg NAME` | input, in call order |
| `out NAME NODE` | output and the node that holds it |
| `node ID OP N OPERANDS...` | operation `OP` on `N` earlier nodes |
| `node ID literal VALUE` | binary64 constant |

Node 5 is \(s^{-2}\), node 6 is \(-\tfrac12 x \cdot x \cdot s^{-2}\), node 7 is \(g\)
and node 9 is \(dg\). The full format is in the
[kernel IR reference](|url|/page/user/reference/kernel-ir-v1.html).

# Command line

```sh
fortgen-codegen BACKEND INPUT [OUTPUT]
```

writes to `OUTPUT`, or to standard output without it.

| `BACKEND` | Emits |
|---|---|
| `fortran` | Fortran subroutine for one point |
| `cuda` | CUDA `__device__` function for one point |
| `metal` | Metal function for one point (real32) |
| `python` | NumPy function |
| `jax` | `jax.numpy` function in binary64 |
| `warp` | NVIDIA Warp `@wp.func` (real64 or real32) |
| `torch` | function of PyTorch tensors |
| `fortad-rule` | Fortran tangent and adjoint routines with the call rule for fortad, see [fortad rules](|url|/page/user/backends.html) |
| `jax-grad`, `torch-grad`, `warp-grad` | the function with a custom gradient from a second IR file with the reverse derivative, see [custom gradients](|url|/page/user/backends.html) |
| `fortran-batch`, `cuda-batch`, `jax-batch`, `warp-batch` | loop, CUDA kernel, `jax.vmap` or `@wp.kernel` over many points, see [Batches](|url|/page/user/batch.html) |

`fortgen-tile` writes register-tile GEMM kernels in assembly, see
[tile kernels](|url|/page/user/reference/tile-kernels.html).

The Python package in
[python/](https://github.com/lazy-fortran/fortgen/tree/main/python) lowers
SymPy expressions to this IR.
