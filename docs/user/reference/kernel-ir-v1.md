title: Kernel IR v1

`fortgen.kernel_ir.v1` is the stable interchange between symbolic frontends
and the fortgen backends. It represents a computation, not computer algebra.

## In-memory contract

A kernel is a topologically ordered DAG. Each node has:

- an operation: `literal`, `symbol`, `constant`, `add`, `mul`, `pow`,
  or `function`,
- a contiguous operand slice containing 1-based indices of earlier nodes,
- a binary64 literal value when the operation is `literal`,
- a canonical name for symbols, constants and functions.

The kernel also carries an ordered list of output roots. Frontends own symbolic
algebra and assumptions. FortGen owns only lowering/source generation.

Canonical constants in v1 are `pi` and `e`. Canonical function names use the
FortSym/SymPy-compatible lowercase vocabulary, with `Min`/`Max` retained for
n-ary extrema.

## Text interchange

The text form is line-oriented and whitespace-separated:

```text
fortgen.kernel_ir.v1
kernel demo
precision real64
target fortran_cpu
arg x
arg y
out result 7
node 1 symbol x
node 2 symbol y
node 3 add 2 1 2
node 4 literal 2.00000000000000000e+00
node 5 pow 2 3 4
node 6 function sin 1 3
node 7 add 2 5 6
end
```

Node IDs must be contiguous and topological. Symbols and names must not contain
whitespace. The supported target names are `default`, `fortran_cpu`,
`fortran_openmp_target`, `fortran_openacc`,
`fortran_openmp_target+fortran_openacc`, `cuda`, `metal` and
`fortran_openmp_simd`. The last one marks the host Fortran leaf with
`!$omp declare simd`. Optional `uniform NAME` records after the `out` records
name its arguments that have one value for all points of a vectorised loop.

The format is versioned. Incompatible semantic changes require a new header.
A new canonical function name is a compatible addition and keeps the `v1`
header: the grammar is unchanged, every earlier file keeps its meaning and its
emitted source, and a reader that predates the name refuses the file (with
`wrong arity for function` or `unsupported function`) instead of misreading
it.

## Batch layouts

Optional `group` and `place` records, after the `arg` and `out` records, lay a
kernel out over a batch of points:

```text
group pts in 2
group fg out 2
group hv out
place x pts 2
place y pts 1
place f fg 2
place g fg 1
place h hv 1
```

`group NAME in|out WIDTH` declares an array `NAME(n, WIDTH)` with one row per
point, and `group NAME in|out` a rank-one array `NAME(n)`. `place NAME GROUP
COLUMN` puts an argument or output in a column. An argument in no group is
uniform: one scalar for the whole batch. Every output is placed, and every
column of an output group holds exactly one output. A group name differs from
the other group names and from the uniform arguments. A reader that predates
these records refuses the file.

| Backend | Batch entry point |
|---|---|
| Fortran (`fortran-batch`) | `name_batch(batch_n, groups..., uniforms...)` passes the group columns to a pure internal procedure with one rank-one dummy per argument and output, whose loop evaluates the kernel body in place. A threaded batch passes blocks of 1024 rows to it from an OpenMP loop |
| CUDA (`cuda-batch`) | one thread per point. Column `c` of a group at `group[(c - 1)*batch_n + i]` |
| JAX (`jax-batch`) | `name_batch(input groups..., uniforms...)` maps the leaf over the rows with `jax.vmap` and returns the output groups |
| Warp (`warp-batch`) | `@wp.kernel` `name_batch(groups..., uniforms...)`, one thread per point. Row `wp.tid()` of each group array |

The Fortran loop contains no call, so its speed does not depend on the
compiler inlining a large leaf. Distinct dummies may not alias, so the
compiler vectorises the loop without runtime overlap checks between columns,
which a loop over the columns of one rank-two array would need.

## Selections

A `function` node named `select_lt`, `select_le`, `select_eq` or `select_ne`
takes four operands `l r a b` and has the value of `a` where `l < r`,
`l <= r`, `l == r` or `l /= r` holds, and of `b` elsewhere. `l > r` is
`select_lt` with `l` and `r` exchanged. Conjunctions and disjunctions nest:
`select(c1, select(c2, a, b), b)` and `select(c1, a, select(c2, a, b))`.

| Backend | `select_lt l r a b` |
|---|---|
| Fortran | `merge(a, b, l < r)` |
| CUDA | `((l < r) ? a : b)` |
| Python | `numpy.where(l < r, a, b)` |
| Metal | refused. Not verified on a device |

The comparison is the IEEE comparison of the working precision: with a NaN
operand `select_ne` yields `a` and the other three yield `b`, and `-0` equals
`+0`. A selection chooses a value, not a region. Both `a` and `b` are earlier
nodes and are always evaluated, so `select_ne(x, 0, sin(x)/x, 1)` still
divides by zero and relies on the quotient being discarded. Where that is not
acceptable, for instance under trapping floating-point exceptions, select the
operand first: `d = select_ne(x, 0, x, 1)`, then `select_ne(x, 0, sin(x)/d, 1)`.
The Fortran emitter refuses a procedure, argument or output named `merge`
beside a selection.

## Extrema

`Min` and `Max` (also `min`, `max`) take two or more operands. Fortran emits
the n-ary intrinsic. CUDA nests `fmin`/`fmax` (`fminf`/`fmaxf` in real32),
NumPy `minimum`/`maximum` and Metal `metal::min`/`metal::max` from left to
right. The backends agree for operands that are not NaN. The result for a NaN
operand and the sign of a zero chosen between `-0` and `+0` are not part of
the contract.

Constants are `pi` and `e`. The Python backend also accepts the imaginary unit
`i`, emitted as `1j`. The Fortran and CUDA backends refuse it, since their
leaves are real.

## Python backend

`emit_python_kernel_ir` (and `fortgen-codegen python`) emits a self-contained
`def name(args):` function that returns one value, or a tuple in declared
output order. It requires the `default` target and `real64`. Literals keep 17
significant digits, so Python parses them to the same binary64 values. Integer
exponents outside the small-power expansion print as integer `**` operands.
Arithmetic broadcasts over NumPy arrays. Functions and `pi`/`e` use
`numpy` ufuncs (`numpy.arcsin`, `numpy.maximum`, ...), imported inside the
function only when used. Functions without a NumPy ufunc (`erf`, `gamma`,
Bessel and elliptic functions) are refused, as are Python keywords and `numpy`
as names. An optional docstring is emitted when it contains no quote,
backslash or control character other than newline. Python scalars follow
Python semantics: for example a negative float base with a noninteger exponent
gives a complex result, where NumPy arrays give NaN.

## Frontend rule

Adapters are thin. A SymPy adapter may translate a SymPy AST
into this IR, but it must not silently reimplement simplification or
differentiation. A FortSym adapter similarly lowers an already-established
`expr_t` DAG. This keeps the IR a neutral boundary and makes differential
testing meaningful.

## Small integer powers

The `small_power_limit` policy expands exact literal integer
powers of magnitude at most its limit (default three). Zero disables this
expansion. Negative powers multiply typed reciprocals, so an overflowing
positive denominator power does not erase a representable reciprocal result.
Noninteger exponents, including adjacent binary64 values, and powers outside
the limit retain the target's general power operation.

This is floating-point source shaping, not faithful rounding of a complete
rational expression. In particular, `a * x**(-1)` remains multiply-after-
reciprocal. It is not fused to `a / x`. The intermediate reciprocal can overflow
although a complete quotient would be finite. Consumers retain their arithmetic
range/error contract. Mathematical negative powers require a nonzero base.
IEEE zero/infinity/NaN classifications and signed zeros are checked separately
without making a finite mathematical claim at a pole. Rigorous enclosure
emission has its own runtime contract and is not changed by this policy.
