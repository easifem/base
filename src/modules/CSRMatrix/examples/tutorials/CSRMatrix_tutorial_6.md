# Tutorial 6: solvers for a nonsymmetric system

Program: [CSRMatrix_tutorial_6.F90](CSRMatrix_tutorial_6.F90)

Read [tutorial 5](CSRMatrix_tutorial_5.md) first.

## Problem

The unknowns are on a grid with 40 x 40 points, which gives 1600 unknowns. The
matrix comes from diffusion with a flow in the x direction. The value is -1.4
for the left neighbour and -0.6 for the right one, so the matrix is not
symmetric. CG does not work for such a matrix.

## Select the solver by its code

`CSRMatrixLinSolve` calls the solver with the code `solverName`. So a program can
read the name of the solver from an input file, for example.

```fortran
CALL CSRMatrixLinSolveInitiate( &
  ipar=ipar, fpar=fpar, W=W, n=n, solverName=code, maxIter=2000_I4B, &
  rtol=rtol, atol=1.0E-30_DFP, KrylovSubspaceSize=subspace)
CALL CSRMatrixLinSolve(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                       W=W, solverName=code, precond=precond, &
                       verbosity=0_I4B)
```

Call `CSRMatrixLinSolveInitiate` again for each solver, because each one needs
another size of `W`.

| Solver | Code | `KrylovSubspaceSize` |
| --- | --- | --- |
| BiCGStab | `bicgstab` | Not used |
| GMRES(20) | `gmres` | 20, the number of steps before a restart |
| IDR(4) | `idrs` | 4, the value of `s` |

## The ILUT preconditioner

ILUT keeps the largest elements of the factors. It has two options:

- `lfil` is the largest number of elements in each row of `L` and of `U`. Here
  it is 5.
- `droptol` is the drop tolerance, relative to the row. ILUT drops smaller
  elements. Here it is `1.0E-3`.

## Comparison

The table has the number of products of the matrix with a vector, `ipar(7)`. The
relative tolerance is `1.0E-10`.

| Solver | No preconditioner | ILUT | Reduction |
| --- | --- | --- | --- |
| BiCGStab | 146 | 18 | 8.1 times |
| GMRES(20) | 230 | 16 | 14 times |
| IDR(4) | 121 | 18 | 6.7 times |

- All the solves succeed. The program also computes the true residual
  `rhs - A sol`, and it is small for each one.
- Without a preconditioner, IDR(4) needs the fewest products and GMRES(20) needs
  the most.
- With ILUT, the three solvers are almost equal. Here the preconditioner is more
  important than the solver.
- With ILUT, GMRES needs only 16 products, so it stops before its first restart.

The table does not show the time. The solvers do different work for each product,
so compare the time too for your own problem.
