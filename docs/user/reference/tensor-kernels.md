title: Tensor-product kernel schedules

`fortgen_tensor_emit` emits a complete cell apply around a scalar Kernel IR v1
leaf. This is a schedule extension, with no change to the scalar interchange
format. No basis, quadrature rule, geometry, or physical operator is implicit.

For dimension `d`, let `T_0` be the tensor product of the supplied interpolation
matrices. `T_a`, for `a=1..d`, replaces direction `a` by its derivative matrix.
The generated apply computes

```
v_h = T_h u                       h = 0..d
f = leaf(v_0, ..., v_d, coefficients)
y = sum_h transpose(T_h) f_h
```

The leaf has `d+1+ncoeff` scalar inputs and `d+1` scalar outputs, in that order.
Output zero is the value/test channel and outputs 1..d are reference gradient
channels. A gradient-only operator sets output zero to zero. Coefficients may
include integration weights. The caller supplies them exactly once. Each
contraction is a sequence of one-dimensional matrix products, costing
O((d+1)*d*p**(d+1)) rather than O(p**(2*d)). Intermediate products are reused
within a channel, but this version does not share partial transforms between
channels.

`tensor_kernel_spec_t` contains `name` (FortGen `str_t`), `dimension` (2 or 3),
`nloc` (2..9), `nq` (`nloc` or `nloc+1`), `batch` (1..256, default 8),
`ncoeff`, `precision` (`PRECISION_REAL32` or `PRECISION_REAL64`), and
`cell_tables` (default false). Invalid extents, precision, identifiers or leaf
arity return empty source, `ok=.false.` and a diagnostic. Scalar IR validation
and supported scalar function rules still apply.

```fortran
source = emit_tensor_fortran(ir, leaf_spec, tensor_spec, ok, message)
source = emit_tensor_cuda(ir, leaf_spec, tensor_spec, ok, message)
```

## CPU ABI and threading

The emitted module is `NAME_module`, exporting `NAME(nc,u,b,db,coef,y)`:

- `0 <= nc <= batch` is the number of active cells in this batch.
- `u(batch,nloc**d)` and `y(batch,nloc**d)` store cells in the leftmost index.
- `b(nq,nloc,d,nt)` and `db(nq,nloc,d,nt)` are per-direction 1D matrices.
  `nt=1` for shared tables and `nt=nc` for cell tables. The latter allows
  non-uniform spline cells, without prescribing their basis construction.
- `coef(batch,nq**d,ncoeff)` follows the leaf's coefficient input order.
- Tensor flattening has direction 1 fastest. Only active cells are written, so
  `y` is `intent(inout)` and rows past `nc` keep their values.
  Inputs and outputs must not alias.

All contraction and copy loops carry `!$omp simd` across cells. The scalar leaf
is private in the same module, allowing inlining. The caller owns OpenMP over
batches and gather/scatter. Compile emitted products with OpenMP and optimization.
Scratch extents are constant, with no allocation in the apply. Explicit
recursion makes scratch private to each call even without compiler recursion
flags. For the largest binary64 case scratch is about 640 KiB per active call.

Binary32 contractions use compensated products and sums, carrying a binary32
low part between stages. The CPU splits IEEE binary32 significands into 12-bit
parts with integer masks, avoiding splitter overflow. CUDA uses native `fmaf`
product residuals. All floating arithmetic and correction storage remain binary32. Binary64 uses a balanced reduction tree. Do not enable
reassociation/fast-math if relying on these roundoff properties. They are not
certified error bounds, and cancellation still affects relative accuracy.

## CUDA ABI and launch

CUDA emission uses the same neutral scalar IR and `emit_cuda_device_ir`. The
export is `extern "C" __global__ void NAME(int nc, const T* u, const T* b,
const T* db, const T* coef, T* y)` with `T=float` or `double`.

Launch a one-dimensional grid of `nc` blocks and one-dimensional blocks of
`round_up(max(nloc,nq)**d,32)` threads (at most 1024 for this size range).
Each block owns a cell, threads own tensor indices, and the 1D matrices and
intermediate values live in static shared memory. The largest binary64 kernel
uses 44320 bytes of shared memory. The device must support these resources.
An undersized/multidimensional block returns without writing output.

CUDA arrays are cell-major: `u[cell*ndof+i]`, `y[cell*ndof+i]`,
`coef[(cell*ncoeff+k)*nquad+q]`. Tables retain Fortran ordering within each
cell: `b[q+nq*(i+nloc*(axis+d*table_cell))]`, where `table_cell=0` for
shared tables, and otherwise the cell index. All indices here are zero based.
The CPU and CUDA packing differ deliberately to match their parallel axes.

## Oracles and measurements

CMake builds `test_tensor_32` and `test_tensor_64`: 64 cases per precision
cover dimensions 2/3, degrees 1..8, quadrature increments 0/1 and both table
layouts. Independent dense Kronecker products check interpolation, all reference
gradients, a fully coupled coefficient leaf and all transpose channels. CPU
also checks empty/partial batches, followed by all eight active cells. The error is the maximum per-cell relative
infinity norm, limited to 1e-14/1e-6. CPU binary32 reference accumulation is
binary64, CUDA uses host long double. Synthetic tables vary across directions
and cells. They are not basis or geometry validation.

Enable `FORTGEN_BUILD_CUDA_TESTING` for `cuda_tensor_32`/`cuda_tensor_64` and the
existing device oracles. See `test/device/README.md` for compiler/architecture
selection. Both device precisions are tested and reported separately.

The CPU executables accept `--benchmark`, timing caller-parallel batches for
3D, shared tables, `nq=nloc`, all degrees. The CUDA executables accept the same
option for a short 256-cell event-timed apply run. They first verify each timed
case against the dense oracle and check all timed outputs afterwards. CPU
records a checksum, CUDA synchronizes events.
Timings exclude allocation, packing, transfer and dense-reference work.
CSV rows give backend, bits, degree, threads, DOFs, repetitions, relative error,
seconds, nominal GFLOP/s and DOF/s (CPU appends a checksum). Nominal FLOPs count
multiply-add as two and omit compensation overhead, address arithmetic, copies
and synchronization. These are apply throughput measurements, not solver rates.
Use `/usr/bin/time -v` (Linux) or `/usr/bin/time -l` (macOS) to retain wall time
and peak RSS beside each command, compiler flags and source revision.

## Horner polynomial kernels

`fortgen_horner_emit` emits the evaluation of a tensor-product polynomial
`p(x) = sum_k c_k prod_j x_j**k_j`, `0 <= k_j <= n_j`, in `d = 1..3` variables,
together with requested partial derivatives, for one point and `nq` quantities
that share it. It needs no scalar leaf.

`horner_kernel_spec_t` holds `name`, `derivatives`, `degree(1:3)` (0..9), `nq`
(a positive compile-time count, or 0 for a runtime argument) and `target`
(`TARGET_FORTRAN_CPU`, `TARGET_FORTRAN_OPENACC`, `TARGET_CUDA` or
`TARGET_METAL`). `derivatives` is a `derivative_set_t` from
`fortgen_derivative_set`, whose dimension is the number of variables:
`partials(d, k)` holds every derivative of total order up to `k`,
`radial_mixed(d)` the value, the gradient and the second derivatives with an
index along variable 1, and `multi_indices(orders)` an explicit list. A set is
held in the output order below and can be narrowed with `of_order(m)`,
`touching(axes)` and `without(alpha)`. FortSym's symbolic jets read the same
type. Invalid input returns empty source, `ok=.false.` and a diagnostic.

`coefficient_type` and `compute_type` use the scalar IR's `TYPE_REAL32` and
`TYPE_REAL64` constants and default to `TYPE_REAL64`. Coefficients may use either
storage type. Computation requires `TYPE_REAL64`, except on Metal, which has
no binary64 type and requires `TYPE_REAL32` for both. Narrow coefficients
are explicitly widened on load, while coordinates, every jet accumulator and
all outputs stay binary64. Unsupported combinations return empty source before
emission. Quantizing coefficient storage is the caller's responsibility and
changes the polynomial. Widening cannot recover the discarded information.
Coordinate units and derivative scales are unchanged.

```fortran
source = emit_horner_kernel(spec, ok, message)
```

The emitted Fortran leaf is the pure subroutine `NAME([nq,] c, x1[, x2, x3], y[, dy, d2y, d3y])`
with `c(nq, 0:n1[, 0:n2, 0:n3])`, quantity index fastest. `y(nq)` is the value
and `d<m>y(n_m, nq)` holds the `n_m` requested derivatives of total order `m`,
ordered by descending multi-index (11, 12, 13, 22, 23, 33 for a Hessian). In one
dimension every output is `(nq)`. The OpenACC leaf adds `!$acc routine seq`.
The CUDA leaf is an `extern "C" __device__` function with pointer arguments
in the same order, `c[iq + nq*(k1 + (n1+1)*(k2 + (n2+1)*k3))]`, and output
`m` at `d<m>y[slot + n_m*iq]`. The Metal leaf is an `inline` binary32 function
with the CUDA layout, `device const float*` coefficients and `thread float*`
outputs, and calls `metal::fma`. The including source provides
`<metal_stdlib>`.

The schedule is nested Horner with direction 1 innermost. Each direction
carries the truncated Taylor jet `q_a = (1/a!) d^a p/dx^a`, whose Horner step
`q_a <- q_(a-1) + x*q_a` is one fused multiply-add, so no coefficient is scaled
inside the recurrence. Only jets that feed a requested output are kept,
structural zeros are removed while emitting, and the coefficient block is read
once in descending memory order. The outputs are the jets times `a!`. The code
is straight-line apart from the quantity loop, with a handful of scalar
accumulators per direction and no local arrays.

With `lanes = .true.` the emitter reduces the outermost direction first. Each
reduction is one loop over contiguous entries, `nq*product(n(1:j-1) + 1)` for
direction `j`, which CPU compilers vectorize. The interface is the same except
that `c` has rank 1. The jets between two reductions are stored in local arrays, so
this form needs `TARGET_FORTRAN_CPU` and a fixed `nq`. It pays off for few
quantities. For four quantities the compiler already vectorizes the quantity
loop of the default schedule. Time per call for `d = 3`, value, gradient and
Hessian, GCC 16 with `-O3 -march=native -ffast-math` on an AMD Ryzen 9 5950X:

| Degree | `nq` | Default | `lanes` |
|---|---|---|---|
| 5 | 1 | 83 ns | 42 ns |
| 5 | 2 | 83 ns | 60 ns |
| 5 | 3 | 152 ns | 97 ns |
| 5 | 4 | 97 ns | 108 ns |
| 3 | 1 | 25 ns | 15 ns |
| 3 | 3 | 47 ns | 58 ns |

`test_horner` compares 23 kernels (degrees 0 to 6, orders 0 to 3, fixed and
runtime `nq`, CPU and OpenACC spellings, both schedules, an explicit order list) at 25 random
points each with a dense monomial sum in extended precision. The error bound is
64 ulp of the summed term magnitudes. `test_cuda_horner` repeats the comparison
on the device under `FORTGEN_BUILD_CUDA_TESTING`.

## Lagrange point kernels

`fortgen_lagrange_emit` emits tensor-product Lagrange interpolation at one
point from nodal values on a uniform stencil, with the optional gradient, for
`d = 1..3` variables and `nq` quantities that share the point. Horner kernels
take monomial coefficients. These take the values at the stencil nodes, as
uniform-mesh field and profile lookups store them.

`lagrange_kernel_spec_t` holds `name`, `dimension` (1..3), `points(1:3)`
(2..10 nodes per direction), `gradient` (default true), `nq` (a positive
compile-time count, or 0 for a runtime argument) and `target`
(`TARGET_FORTRAN_CPU` or `TARGET_FORTRAN_OPENACC`). Invalid input returns empty
source, `ok=.false.` and a diagnostic.

```fortran
source = emit_lagrange_kernel(spec, ok, message)
```

The emitted leaf is the pure subroutine
`NAME([nq,] f, t1[, t2, t3], h1[, h2, h3], y[, dy])` with `f(nq, n1[, n2, n3])`,
quantity index fastest. `t_j` is the point in mesh steps from the first
stencil node, so the nodes sit at `t_j = 0..n_j-1`. `h_j` is the reciprocal
mesh step and scales only the gradient. `y(nq)` is the value and `dy(d, nq)`
the gradient with respect to the physical coordinates. The OpenACC leaf adds
`!$acc routine seq`.

The weights of each direction are straight-line prefix and suffix products of
`t - k` and their derivatives, with the integer node denominators folded into
constants, so no division depends on the point. The nodal block is contracted
one direction at a time, carrying the value and one derivative channel per
direction. For a cubic stencil in three variables this is about half the cost
of a hand-written closed-form evaluation that forms all node products.

`test_lagrange` compares 10 kernels (one to three variables, 2 to 10 nodes,
fixed and runtime `nq`, with and without gradient, CPU and OpenACC spellings)
at 25 random points inside and slightly outside the stencil with a dense
product formula in extended precision. The error bound is 64 ulp of the summed
term magnitudes.
