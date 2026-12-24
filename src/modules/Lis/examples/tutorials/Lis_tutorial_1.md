# Tutorial 1: CG with the Jacobi preconditioner

Program: [Lis_tutorial_1.F90](Lis_tutorial_1.F90)

## Problem

The matrix has 50 rows, with 2 on the diagonal and -1 next to it. It is
symmetric positive definite, so CG can solve the system. The exact solution is
`x(i) = i`, and the right-hand side is `b = A x`.

## Steps

1. Make the matrix as a `CSRMatrix_`, and compute `b` with `MatVec`.
2. Copy the matrix and the vector to LIS.
   - `lis_matrix_import_csr` copies the arrays. It accepts indices that start
     from 1, so the arrays of `CSRMatrix_` need no change.
   - `lis_matrix_assemble` finishes the matrix.
   - `lis_vector_duplicate(amat, b)` makes a vector with the size of the matrix.
   - `lis_vector_import_real64` copies the values.
3. Create the solver, set its options, and call `lis_solve`.
4. Copy the solution back with `lis_vector_export_real64`, and check it.

## Solver options

| Option | Meaning |
| --- | --- |
| `-i cg` | Solver |
| `-p jacobi` | Preconditioner |
| `-maxiter 200` | Maximum number of iterations |
| `-tol 1.0e-12` | Tolerance of the relative residual |

## Good to know

- Every LIS function returns an error code. The subroutine `Check` stops the
  program if the code is not `LIS_SUCCESS`.
- `lis_solve` returns `LIS_SUCCESS` also when the solver does not converge.
  Always read the status with `lis_solver_get_status`.

## Output

```txt
status = 0
iterations = 50
```
