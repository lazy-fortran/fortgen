title: Kernel programs

A kernel program is a procedure in a subset of Fortran that advances one marker, cell
or sample. From one source, fortgen writes

- Fortran for a block of lanes, which the compiler turns into vector instructions,
- C++ for one thread of CUDA or Metal.

The program is ordinary Fortran. Compiled as it is, it is the reference that the
generated code is tested against.

# Language

| Element | Supported |
|---|---|
| Types | `real`, `integer` and `logical` with a kind, derived types of these with fixed array sizes |
| Procedures | `pure` subroutines and functions that call each other, `f(a) result(y)` |
| Control | `if`, `do` with a counter and step 1, `do` without a counter, `exit` |
| Arrays | up to three dimensions with constant bounds and constant subscripts |
| Tables | pointers of a derived type, read at any subscript |
| Splines | `call bspline_sums(nodes, corner, stride2, stride3, w, sums)`, the sums of a tensor-product B-spline with the weights `w` |
| Integers | `iand`, `ior`, `ieor`, `shiftl`, `shiftr`, `transfer` between equal sizes |

A construct outside of this is an error with its line, never ignored.

# Use

```fortran
call parse_program(source, p, ok, message)
instance%procedure = str('step')
instance%name = str('step_plain')
instance%bind = [str('kind=0')]
instance%uniform = [str('t')]
call flatten_program(p, instance, parts, ok, message)
do k = 1, size(parts)
    call emit_program_lanes(parts(k), text)
end do
```

| Component of `instance_t` | Meaning |
|---|---|
| `bind` | arguments with a value known now, which decides branches and array sizes |
| `uniform` | arguments that all lanes share |
| `kinds` | kinds to replace, such as `wp=dp` for a version in double precision |
| `external` | procedures that stay calls of an instance generated separately |

`parts` holds the procedure last, after the procedures and formulas that it calls.

# Generated code

- Every value is computed once, in the outermost place that needs it.
- Loops over constant ranges are unrolled unless they contain an `exit`, or their body has
  150 statements or more and the counter is no subscript, argument or bound.
- A procedure of 100 statements or more that is called twice with the same constants
  stays one procedure. The same holds for a formula of 12 statements or more.
- A table is read only where the program reads it. In lanes that skip the read, the
  subscript is replaced by a valid one.
- Each variable keeps the name and the kind that it has in the program. A comment names
  the procedure of the program that a group of statements comes from.
- In a block of lanes a branch assigns under a mask. A branch of 60 operations or more
  is skipped if no lane takes it, and a loop runs until every lane has left it.

Lanes do not affect each other. Results differ from those of the program by rounding,
because the compiler contracts products and sums differently.
