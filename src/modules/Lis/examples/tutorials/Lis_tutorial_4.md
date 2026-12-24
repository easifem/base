# Tutorial 4: a system with constraints

Program: [Lis_tutorial_4.F90](Lis_tutorial_4.F90)

## Problem

`K` is the five-point Laplace matrix on a 20 x 20 grid. The mean value of the
solution must be 1, 2, 3 and 4 in the four quarters of the grid. Lagrange
multipliers `p` add these constraints:

```txt
| K  G^T | | u |   | 0 |
| G   0  | | p | = | g |
```

This is a saddle point system. It is symmetric, but not positive definite, so CG
is not suitable.

## Preconditioner

The preconditioner `kkt` uses the two blocks of the matrix:

| Option | Meaning |
| --- | --- |
| `-p kkt` | Preconditioner for saddle point systems |
| `-kkt_primal 400` | Number of unknowns in `u` |
| `-kkt_triangular 1` | Diagonal approximation of the Schur complement |
| `-kkt_triangular 2` | Dense Schur complement, for at most 64 constraints |
| `-scale none` | No scaling of the matrix |

The program puts all the unknowns of `u` first, and the multipliers last. The
pattern also has the diagonal of the zero block.

## Output

| Schur complement | Iterations |
| --- | --- |
| Diagonal | 71 |
| Dense | 27 |

The program also computes `G u`, which gives the mean values 1, 2, 3 and 4.
