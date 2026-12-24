# Tutorial 5: several right-hand sides

Program: [Lis_tutorial_5.F90](Lis_tutorial_5.F90)

## Problem

The matrix is the five-point Laplace matrix on a 40 x 40 grid. There are four
right-hand sides, each with a load at one node.

## Block CG

Block CG solves for all the right-hand sides together. Each solution uses the
search directions of the others, so the solver needs fewer iterations.

```fortran
ierr = lis_solve_block_pcg_diag(amat, nrhs, b, x, invdiag, maxIter, rtol, &
                                blockSteps, scalarSteps, relRes)
```

- `b` and `x` are arrays of `TYPE(LIS_VECTOR)`. `x` has the initial guess.
- `invdiag` is the inverse of the diagonal, so this is the Jacobi
  preconditioner. All its values must be positive.
- `blockSteps` is the number of iterations with all the right-hand sides.
- `scalarSteps(j)` is the number of extra iterations for the right-hand side `j`
  alone. The block iterations stop when one right-hand side converges.
- The function takes no solver object and no option string.

The matrix must be symmetric positive definite.

## Output

| Method | Iterations |
| --- | --- |
| CG, one by one | 141, 143, 143, 141 |
| Block CG, together | 88 |
| Block CG, extra | 0, 31, 31, 0 |
