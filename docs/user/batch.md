title: Batches

`group` and `place` records lay the kernel out over a batch of \(n\) points.
Appended to the IR of the [user guide](|url|/page/user/index.html):

```text
group xs in
group gd out 2
place x xs 1
place g gd 1
place dg gd 2
```

| Record | Meaning |
|---|---|
| `group NAME in\|out` | array `NAME(n)` |
| `group NAME in\|out WIDTH` | array `NAME(n, WIDTH)`, one row per point |
| `place NAME GROUP COLUMN` | argument or output `NAME` in column `COLUMN` |

An argument in no group, here `s`, is one scalar for the whole batch.

# Fortran

```sh
fortgen-codegen fortran-batch gauss_batch.fgir gauss_batch.f90
```

```fortran
{!build/doc-media/gauss_batch.f90!}
```

The internal procedure receives each column as its own rank-one dummy, so the
compiler vectorises the loop without overlap checks.

# CUDA

```sh
fortgen-codegen cuda-batch gauss_batch.fgir gauss_batch.cu
```

```c
{!build/doc-media/gauss_batch.cu!}
```

One thread per point. Column \(c\) of a group is at offset \((c-1)\,n\).

# JAX

```sh
fortgen-codegen jax-batch gauss_batch.fgir gauss_batch_jax.py
```

```python
{!build/doc-media/gauss_batch_jax.py!}
```

# Warp

```sh
fortgen-codegen warp-batch gauss_batch.fgir gauss_batch_warp.py
```

```python
{!build/doc-media/gauss_batch_warp.py!}
```

```python
wp.launch(gauss_batch, dim=n, inputs=[xs, gd, s])
```

One thread per point. A group of width 0 is a `wp.array` of shape \((n)\), a
wider group a `wp.array2d` of shape \((n, w)\).
