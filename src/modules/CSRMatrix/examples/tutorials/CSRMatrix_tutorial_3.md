# Tutorial 3: assemble and solve a finite element system

Program: [CSRMatrix_tutorial_3.F90](CSRMatrix_tutorial_3.F90)

## Problem

The equation is `-u'' = 2` for `0 < x < 1`, with `u(0) = 1` and `u(1) = 3`. The
solution is `u = 1 + 3 x - x^2`. The mesh has five elements with two nodes:

```text
1 --- 2 --- 3 --- 4 --- 5 --- 6
```

## Assembly

1. Set the pattern. Two nodes are connected if they are in the same element, so
   call `SetSparsity` for each node of each element. Then call
   `SetSparsity(mat)` once.
2. Add the element matrices with `Add`:

```fortran
CALL Add(obj=mat, nodenum=con, VALUE=ke, scale=1.0_DFP)
```

For a second assembly with the same pattern, first set all the values to zero
with `Set(obj=mat, VALUE=0.0_DFP)`.

## Boundary conditions

The order of the steps is important:

1. Subtract the product of the matrix and the given values from the right-hand
   side.
2. Put the given values in the right-hand side.
3. Call `ApplyDBC`. It sets the rows and the columns to zero, and the diagonal
   to one. A symmetric matrix stays symmetric.

Step 1 needs the columns that `ApplyDBC` sets to zero, so it must come first.

```fortran
CALL MatVec(obj=mat, x=given, y=rhs, addContribution=.TRUE., scale=-1.0_DFP)
rhs(dbc) = given(dbc)
CALL ApplyDBC(obj=mat, dbcptrs=dbc)
```

This is the matrix after `ApplyDBC`:

```text
         matrix with the boundary conditions        
----------------------------------------------------
 1.0000   0.0000   0.0000   0.0000   0.0000   0.0000
 0.0000  10.0000  -5.0000   0.0000   0.0000   0.0000
 0.0000  -5.0000  10.0000  -5.0000   0.0000   0.0000
 0.0000   0.0000  -5.0000  10.0000  -5.0000   0.0000
 0.0000   0.0000   0.0000  -5.0000  10.0000   0.0000
 0.0000   0.0000   0.0000   0.0000   0.0000   1.0000
```

## Direct solver

`LinSolve` uses SuperLU. It factors the matrix and keeps the factors. For
another right-hand side with the same matrix, use `isFactored=.TRUE.`. This is
much faster than a new factorization.

```fortran
CALL LinSolve(X=u, A=mat, B=rhs, info=info)
CALL LinSolve(X=u, A=mat, B=rhs, isFactored=.TRUE., info=info)
```

Do not use the old factors if the values of the matrix change. `DEALLOCATE`
releases them.

## Output

The program solves two problems with the same matrix. In the second one the
boundary values are zero, and the solution is `u = x - x^2`. `info` is 0, which
is success, for both.

| `x` | First, solver | First, exact | Second, solver | Second, exact |
| --- | --- | --- | --- | --- |
| 0.0 | 1.00000 | 1.00000 | 0.00000 | 0.00000 |
| 0.2 | 1.56000 | 1.56000 | 0.16000 | 0.16000 |
| 0.4 | 2.04000 | 2.04000 | 0.24000 | 0.24000 |
| 0.6 | 2.44000 | 2.44000 | 0.24000 | 0.24000 |
| 0.8 | 2.76000 | 2.76000 | 0.16000 | 0.16000 |
| 1.0 | 3.00000 | 3.00000 | 0.00000 | 0.00000 |

In this problem the finite element solution is exact at the nodes. This is not
true for most problems.
