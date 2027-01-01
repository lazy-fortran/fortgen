# Changelog

## Unreleased
- Kernel programs: procedures with branches, loops and table reads in a subset of
  Fortran, written for vector lanes, CUDA and Metal from one source.
- Kernel programs: a table entry that all lanes read in a loop is read once.
- Lines of generated source break outside of parentheses where possible.
- Target `fortran_openmp_simd`: a Fortran leaf with `!$omp declare simd`.

## 0.2.0 (2026-11-14)
- Shared scalar and exact-expression intermediate representations.
- Fortran, CUDA and Python emission, target and precision descriptors,
  tensor-product interpolation and reusable text generation utilities.
- Citation metadata and user-facing verification limits.

Released versions are listed on the
[releases page](https://github.com/lazy-fortran/fortgen/releases).
