# Tutorial 3: reuse the preconditioner

Program: [Lis_tutorial_3.F90](Lis_tutorial_3.F90)

## Problem

This is a heat problem on a 40 x 40 grid, with the backward Euler method. Each
time step solves

```txt
(c I + K) u_new = c u_old + f,   c = 1 / dt
```

`K` is the five-point Laplace matrix and `f = 1`. The time step `dt` grows by 10%
in each step. This changes the diagonal of the matrix a little. An old
preconditioner is then still good, and it saves the time to make a new one.

## Share the arrays

Tutorial 1 copies the matrix. Here LIS uses the arrays of `CSRMatrix_` directly,
with `lis_matrix_set_csr`. This has four rules:

- The indices must start from 0, so the program makes the arrays `ia` and `ja`.
- The arrays need the `TARGET` attribute.
- Destroy the LIS matrix before you release the arrays.
- After you change the values, call `lis_matrix_mark_values_changed`.

## Reuse

| Function | Use |
| --- | --- |
| `lis_solver_set_sequence_policy` | `LIS_SEQUENCE_POLICY_MANUAL`: you decide about the reuse |
| `lis_solver_set_sequence_precon_max_age` | Maximum age of a preconditioner |
| `lis_solve_sequence` | Solve, and keep the preconditioner for the next call |
| `lis_solver_get_sequence_precon_age` | Age of the preconditioner, 0 if it is new |

## Output

The maximum age is 2, so LIS makes a new preconditioner in steps 1 and 4. The
old ones need no extra iterations.

| Step | Age | Iterations |
| --- | --- | --- |
| 1 | 0 | 11 |
| 2 | 1 | 11 |
| 3 | 2 | 11 |
| 4 | 0 | 11 |
| 5 | 1 | 11 |
| 6 | 2 | 11 |
