# Tutorial 2: products and parts of a matrix

Program: [CSRMatrix_tutorial_2.F90](CSRMatrix_tutorial_2.F90)

## Problem

The matrix is the one of [tutorial 1](CSRMatrix_tutorial_1.md), and
`x = [1, 2, 3, 4]`.

```text
    | 4 1 0 0 |
A = | 2 5 3 0 |
    | 0 0 6 0 |
    | 7 0 0 8 |
```

## Products with a vector

`MatVec` has options for the most common products:

| Options | Product | Result |
| --- | --- | --- |
| none | `y = A x` | 6, 21, 18, 39 |
| `addContribution=.TRUE., scale=-1.0_DFP` | `y = y - A x`, with `y = 100` before | 94, 79, 82, 61 |
| `isTranspose=.TRUE.` | `y = A^T x` | 36, 11, 24, 32 |

The second form is good for a residual. The third one does not make the
transposed matrix.

## Rows, columns and the diagonal

| Routine | Result |
| --- | --- |
| `GetRow`, row 2 | 2, 5, 3, 0 |
| `GetColumn`, column 1 | 4, 2, 0, 7 |
| `GetDiagonal` | 4, 5, 6, 8 |

A row is fast to get, because its elements are next to each other in memory. A
column is slow, because the routine must search all the rows.

## Parts of the matrix

`GetLowerTriangle` gives the lower triangle with the diagonal. `Initiate` with
the row limits `i1`, `i2` and the column limits `j1`, `j2` copies a block:

```fortran
CALL Initiate(obj=part, obj2=mat, i1=1_I4B, i2=2_I4B, j1=2_I4B, j2=4_I4B)
```

```text
       A(1:2, 2:4)       
-------------------------
1.00000  0.00000  0.00000
5.00000  3.00000  0.00000
```

## Scale and add

`Scal` multiplies a matrix by a number. `Initiate` with two matrices computes
`obj1 + scale * obj2`. The two patterns can be different.

```fortran
CALL Initiate(obj=part, obj2=mat)          ! copy
CALL Scal(obj=part, a=2.0_DFP)             ! part = 2 A
CALL Initiate(obj=total, obj1=mat, obj2=part, scale=10.0_DFP)
```

The result is `A + 10 (2 A) = 21 A`:

```text
           A + 10 (2 A)           
----------------------------------
 84.000   21.000    0.000    0.000
 42.000  105.000   63.000    0.000
  0.000    0.000  126.000    0.000
147.000    0.000    0.000  168.000
```
