# LIS tutorials

These tutorials show how to use the LIS library from Fortran, with the module
`lis` and `easifemBase`. Each one is a complete program that checks its result.
Read them in this order.

| Tutorial | Topic |
| --- | --- |
| [1](Lis_tutorial_1.md) | Solve a small system with CG and the Jacobi preconditioner |
| [2](Lis_tutorial_2.md) | Solve an elasticity problem with algebraic multigrid and rigid body modes |
| [3](Lis_tutorial_3.md) | Reuse the preconditioner when the matrix changes in each time step |
| [4](Lis_tutorial_4.md) | Solve a system with constraints (a saddle point system) |
| [5](Lis_tutorial_5.md) | Solve for several right-hand sides together with block CG |

## Run a tutorial

Install `easifemBase` with `USE_LIS` first. Then run a tutorial from this
folder:

```sh
easifem run Lis_tutorial_1.F90
```

The file `runner.toml` has the build options.
