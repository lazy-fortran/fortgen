title: Fortran API

The command line is a thin program over the library. As an fpm dependency:

```toml
[dependencies]
fortgen = { git = "https://github.com/lazy-fortran/fortgen" }
```

This program reads `gauss.fgir` from the [user guide](|url|/page/user/index.html)
and prints its CUDA leaf.

```fortran
{!example/emit_gauss.f90!}
```

Output:

```c
{!build/doc-media/emit_gauss.txt!}
```

Every emitter returns the source as `str_t` and reports failure through `ok`
and `message` instead of stopping. The kernel IR can also be built in memory
as `kernel_ir_t`, see [[fortgen_kernel_ir]] and [[fortgen_kernel_emit]].
