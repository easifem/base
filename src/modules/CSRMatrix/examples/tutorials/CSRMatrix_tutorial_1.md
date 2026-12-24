# Tutorial 1: make a matrix and read its values

Program: [CSRMatrix_tutorial_1.F90](CSRMatrix_tutorial_1.F90)

## Problem

The matrix has 16 elements, but only eight are not zero. `CSRMatrix_` stores
only these eight.

```text
    | 4 1 0 0 |
A = | 2 5 3 0 |
    | 0 0 6 0 |
    | 7 0 0 8 |
```

## Make the matrix from the CSR arrays

Use this way if you already have the three arrays.

| Array | Content | Here |
| --- | --- | --- |
| `A` | The values, row by row | 4, 1, 2, 5, 3, 6, 7, 8 |
| `JA` | The column of each value | 1, 2, 1, 2, 3, 3, 1, 4 |
| `IA` | The position where each row starts, then `SIZE(A) + 1` | 1, 3, 6, 7, 9 |

```fortran
CALL Initiate(obj=mat, A=A, JA=JA, IA=IA)
```

## Make the matrix from its pattern

Use this way if you know the pattern first and the values later, as in the
finite element method.

```fortran
CALL Initiate(obj=mat2, nrow=4_I4B, ncol=4_I4B)
CALL SetSparsity(obj=mat2, row=1_I4B, col=[2_I4B, 1_I4B])
! ... the other rows
CALL SetSparsity(mat2)
CALL Set(obj=mat2, irow=1_I4B, icolumn=1_I4B, VALUE=4.0_DFP)
```

- The columns of a row can be in any order. You can repeat a column, and call
  `SetSparsity` several times for the same row.
- The last call, without `row` and `col`, is necessary. It sorts the columns,
  removes the repeated ones, and allocates the values, which are zero.

## Output

| Call | Result |
| --- | --- |
| `Shape(mat)` | 4, 4 |
| `GetNNZ(mat)` | 8 |
| `Get(mat, 2, 3)` | 3 |
| `Get(mat, 1, 4)`, not stored | 0 |
| `GetNNZ(mat2)` | 8 |

The second way gives the same matrix. The program also tries to set `A(1, 4)` to
9. This element is not in the pattern, so `Set` ignores it without an error
message, and the matrix does not change:

```text
          the same matrix         
----------------------------------
4.00000  1.00000  0.00000  0.00000
2.00000  5.00000  3.00000  0.00000
0.00000  0.00000  6.00000  0.00000
7.00000  0.00000  0.00000  8.00000
```
