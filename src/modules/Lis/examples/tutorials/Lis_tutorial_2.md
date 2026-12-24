# Tutorial 2: elasticity with algebraic multigrid

Program: [Lis_tutorial_2.F90](Lis_tutorial_2.F90)

## Problem

A square in plane strain is fixed at the left side, and a load pulls the right
side down. The mesh has 40 x 40 bilinear elements, which gives 3362 degrees of
freedom. The material has `lambda = mu = 1`.

The rows of the fixed nodes have only a 1 on the diagonal. The columns are also
removed, so the matrix stays symmetric.

## Rigid body modes

The preconditioner `mfamg` is an algebraic multigrid method (AMG). It needs
vectors that the coarse levels must represent well. In elasticity these are the
rigid body modes, because they give no strain. In 2D there are three:

| Mode | x component | y component |
| --- | --- | --- |
| Translation in x | 1 | 0 |
| Translation in y | 0 | 1 |
| Rotation | -(y - 0.5) | x - 0.5 |

The modes are zero at the fixed nodes. Give them to the solver after the
options, and before the solve:

```fortran
ierr = lis_solver_set_amg_coarse_basis(solver, 3_LIS_INT, modes)
```

`mfamg` stops with an error if it gets no vector.

## Solvers

The program solves the system three times:

- CG with Jacobi,
- FGMRES with AMG and the two translations,
- FGMRES with AMG and all three modes.

## Output

| Preconditioner | Iterations |
| --- | --- |
| Jacobi | 266 |
| AMG with translations | 88 |
| AMG with rigid body modes | 81 |

One AMG iteration costs more than one Jacobi iteration, so compare the time too
for your own problem.
