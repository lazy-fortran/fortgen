title: Fortran, CUDA, JAX and Warp

The kernel \(g\), \(dg\) of the [user guide](|url|/page/user/index.html) through four backends.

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

## Custom gradient

```sh
fortgen-codegen warp-grad gauss.fgir gauss_vjp.fgir gauss_warp.py
```

`gauss_vjp.fgir` is the reverse derivative as a second kernel. Its arguments
are those of `gauss`, then one adjoint per output in `out` order. Its outputs
are one adjoint per argument, in argument order:

$$\bar x_i = \sum_j \bar y_j \, \frac{\partial y_j}{\partial x_i}.$$

The emitted module holds the `@wp.func` and a `@wp.func_grad(gauss)` that adds
each $\bar x_i$ to `wp.adjoint[x_i]`. `wp.Tape` then uses this derivative
instead of differentiating the `@wp.func`. The frontend computes it
symbolically, for example `kernel(...).vjp()` in the Python package with
`sympy.diff`, so the tape gets the exact, simplified derivative.
