title: Fortran, CUDA, JAX, PyTorch and Warp

The kernel \(g\), \(dg\) of the [user guide](|url|/page/user/index.html) through five backends.

# Fortran

```sh
fortgen-codegen fortran gauss.fgir gauss.f90
```

```fortran
{!build/doc-media/gauss.f90!}
```

# CUDA

```sh
fortgen-codegen cuda gauss.fgir gauss.cu
```

```c
{!build/doc-media/gauss.cu!}
```

Outputs are pointers. The caller writes the `__global__` kernel around this
leaf, or uses `cuda-batch` ([Batches](|url|/page/user/batch.html)).

# JAX

```sh
fortgen-codegen jax gauss.fgir gauss_jax.py
```

```python
{!build/doc-media/gauss_jax.py!}
```

The function accepts `jax.jit`, `jax.vmap` and `jax.grad`. Outputs come back as
a tuple in `out` order. The `python` backend emits the same function with
`numpy` in place of `jax.numpy`.

# PyTorch

```sh
fortgen-codegen torch gauss.fgir gauss_torch.py
```

```python
{!build/doc-media/gauss_torch.py!}
```

The function takes tensors on any device, in float64 or float32, and returns a
tensor or a tuple in `out` order. Literals are Python floats, so they take the
dtype of the tensors. A literal argument of a torch function becomes a 0-d
tensor. `torch.autograd` differentiates the operations.

# Warp

```sh
fortgen-codegen warp gauss.fgir gauss_warp.py
```

```python
{!build/doc-media/gauss_warp.py!}
```

The `@wp.func` returns the outputs as a tuple in `out` order. Unpack it in the
calling kernel: `wp.Tape` propagates gradients through `g, dg = gauss(x, s)`,
while Warp 1.20 returns a zero gradient, without an error, through an
element of a tuple variable such as `v = gauss(x, s)` followed by `v[1]`
([NVIDIA/warp#2099](https://github.com/NVIDIA/warp/issues/2099)). Literals are
typed as `wp.float64`, or `wp.float32` with
`precision real32`. Warp has no inverse hyperbolic or gamma function and no
complex scalar, so kernels that use them are refused.

# Custom gradients

```sh
fortgen-codegen jax-grad   gauss.fgir gauss_vjp.fgir gauss_jax.py
fortgen-codegen torch-grad gauss.fgir gauss_vjp.fgir gauss_torch.py
fortgen-codegen warp-grad  gauss.fgir gauss_vjp.fgir gauss_warp.py
```

`gauss_vjp.fgir` is the reverse derivative as a second kernel. Its arguments
are those of `gauss`, then one adjoint per output in `out` order. Its outputs
are one adjoint per argument, in argument order:

$$\bar x_i = \sum_j \bar y_j \, \frac{\partial y_j}{\partial x_i}.$$

Each framework then uses this derivative instead of differentiating the
primal function:

| Backend | `gauss` in the module | Reverse rule |
|---|---|---|
| `jax-grad` | `jax.custom_vjp` function | `_gauss_bwd` calls the reverse kernel |
| `torch-grad` | function applying a `torch.autograd.Function` | its `backward` calls the reverse kernel |
| `warp-grad` | `@wp.func` | `@wp.func_grad(gauss)` adds each $\bar x_i$ to `wp.adjoint[x_i]` |

In JAX and PyTorch, the adjoint of an argument broadcast against the others is
summed back to that argument's shape. The PyTorch arguments are tensors. The
frontend computes the reverse kernel symbolically, for example
`kernel(...).vjp()` in the Python package with `sympy.diff`, so the framework
gets the exact, simplified derivative.

# fortad rules

```sh
fortgen-codegen fortad-rule gauss.fgir gauss_jvp.fgir gauss_vjp.fgir gauss_rule.f90
```

A Fortran program that calls the kernel `gauss` and is differentiated by
[fortad](https://github.com/lazy-fortran/fortad) should use the kernel's exact
derivative instead of fortad differentiating the generated expression again.
`gauss_jvp.fgir` is the forward derivative as a kernel: the arguments of
`gauss`, then one tangent per argument, returning one tangent per output.
`gauss_vjp.fgir` is the reverse derivative as above.

`gauss_rule.f90` holds `gauss_jvp`, `gauss_vjp` and `gauss_adjoint`, which
adds the reverse derivative to the input adjoints as fortad's rules require.
Its header gives the rule for `fortad --call-rule` and for
`fad_add_call_rule`, with one intent per argument (`in` for the kernel's
arguments, `out` for its outputs), so that fortad can differentiate calls of
the kernel also inside loops. `kernel(...).emit_fortad_rule()` in the Python package
builds both derivative kernels with `sympy.diff`.

