title: Fortran, CUDA and JAX

The kernel \(g\), \(dg\) of the [user guide](|url|/page/user/index.html) through three backends.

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
