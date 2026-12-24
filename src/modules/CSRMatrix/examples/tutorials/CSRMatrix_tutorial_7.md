# Tutorial 7: reorder a matrix

Program: [CSRMatrix_tutorial_7.F90](CSRMatrix_tutorial_7.F90)

Read [tutorial 5](CSRMatrix_tutorial_5.md) first.

## Problem

The unknowns are on a grid with 30 x 30 points, which gives 900 unknowns, but
their numbers are mixed. A mesh generator can give such numbers. Then connected
points have very different numbers, the bandwidth is large, and ILU0 is less
accurate.

The reverse Cuthill-McKee (RCM) ordering gives similar numbers to connected
points.

## Steps

1. Compute the ordering. `reorder%PERM(i)` is the old number of the new row `i`.
2. Reorder the matrix. Use the same ordering for rows and columns, so the matrix
   stays symmetric.
3. Reorder the right-hand side.
4. Solve the new system.
5. Go back to the old numbers with `isInverse=.TRUE.`. Do not forget this step,
   because the solution has the new numbers.

```fortran
CALL ReverseCuthillMcKee(reorder=reorder, csrMat=mat)
matNew = Permute(obj=mat, rowPERM=reorder, colPERM=reorder)
CALL PermuteVector(reorder=reorder, x=rhs, y=rhsNew)
! ... solve matNew * solNew = rhsNew
CALL PermuteVector(reorder=reorder, x=solNew, y=sol, isInverse=.TRUE.)
```

## Comparison

The program solves both systems with CG and ILU0. The relative tolerance is
`1.0E-10`.

| Ordering | Bandwidth | Products |
| --- | --- | --- |
| Mixed numbers | 690 | 52 |
| RCM | 30 | 36 |

- The bandwidth is 23 times smaller. The new value is equal to the number of
  points in one direction of the grid.
- CG needs 31% fewer products. The matrix has the same values in both cases, and
  ILU0 stores the same number of elements. Only the order is different.
- Both solves succeed. After the return to the old numbers, the error is below
  `1.0E-7`.
