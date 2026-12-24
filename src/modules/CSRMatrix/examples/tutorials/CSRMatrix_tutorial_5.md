# Tutorial 5: CG with a preconditioner

Program: [CSRMatrix_tutorial_5.F90](CSRMatrix_tutorial_5.F90)

## Problem

The unknowns are on a grid with 40 x 40 points, which gives 1600 unknowns. The
matrix comes from diffusion, so it is symmetric positive definite. The
coefficient is 1 in the left half of the grid and 100 in the right half. This
makes the system hard to solve.

The program chooses the solution first (all unknowns are 1) and computes the
right-hand side from it. So it can check the error of each solve.

## Solve with CG

1. Call `CSRMatrixLinSolveInitiate`. It sets the options, and allocates `ipar`,
   `fpar` and `W`.
2. Set `sol` to the initial guess.
3. Call `CSRMatrix_CG`. Use `verbosity=0` to print no report.
4. Check `ipar(1)`. It is 0 on success and negative on failure.

The solver stops if `norm(rhs - A sol) <= rtol * norm(rhs) + atol`. Here `rtol`
is `1.0E-10`.

## Add a preconditioner

Make it with `SetPrecondition`, and give it to the solver:

```fortran
CALL SetPrecondition(obj=mat, precond=precond, name=TypePrecondOpt%ssor, &
                     omega=1.6_DFP)
CALL CSRMatrix_CG(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, W=W, &
                  precond=precond, verbosity=0_I4B)
```

| Preconditioner | Description | Option |
| --- | --- | --- |
| Jacobi | Uses only the diagonal. It is the cheapest | - |
| SSOR | Uses the triangles of the matrix | `omega`, between 0 and 2 |
| ILU0 | Approximate factors with the pattern of the matrix | - |
| ILUK | Approximate factors with more elements | `lfil`, the level of fill |

Do not use ILUT, ILUTP, ILUD and ILUDP with CG. Their factors are not symmetric.

## Comparison

`ipar(7)` is the number of products of the matrix with a vector. All the solves
succeed, with an error below `1.0E-6`.

| Preconditioner | Products | Reduction |
| --- | --- | --- |
| none | 697 | 1 |
| Jacobi | 127 | 5.5 times |
| ILU0 | 49 | 14 times |
| SSOR, `omega=1.6` | 35 | 20 times |
| ILUK, `lfil=2` | 26 | 27 times |

- Jacobi already helps a lot, because the values of the diagonal are very
  different in the two halves of the grid.
- SSOR is better than ILU0 here, but this depends on `omega`. Try some values
  for your problem.
- ILUK needs the fewest products, but its factors need more memory and time.

The table does not show the time. One iteration with SSOR, ILU0 or ILUK costs
more than one with Jacobi, so compare the time too for your own problem.
