# CSRMatrix tutorials

These tutorials show how to use `CSRMatrix_`, the sparse matrix of `easifemBase`.
Each one is a complete program with comments. Read them in this order.

| Tutorial | Topic | Main routines |
| --- | --- | --- |
| [1](CSRMatrix_tutorial_1.F90) | Make a matrix and read its values | `Initiate`, `SetSparsity`, `Set`, `Get` |
| [2](CSRMatrix_tutorial_2.F90) | Multiply with a vector, and get parts of the matrix | `MatVec`, `GetRow`, `GetColumn`, `GetDiagonal`, `Scal` |
| [3](CSRMatrix_tutorial_3.F90) | Assemble a finite element matrix, apply boundary conditions, and solve with the direct solver | `Add`, `ApplyDBC`, `LinSolve` |
| [4](CSRMatrix_tutorial_4.F90) | Use several degrees of freedom at each node | `DOF_`, `Add`, `GetValue` |
| [5](CSRMatrix_tutorial_5.F90) | Solve a symmetric system with CG and a preconditioner | `CSRMatrixLinSolveInitiate`, `CSRMatrix_CG`, `SetPrecondition` |
| [6](CSRMatrix_tutorial_6.F90) | Solve a nonsymmetric system, and compare solvers | `CSRMatrixLinSolve` |
| [7](CSRMatrix_tutorial_7.F90) | Reorder a matrix to improve the preconditioner | `ReverseCuthillMcKee`, `Permute`, `PermuteVector` |

## Run a tutorial

Install `easifemBase` first. Then run a tutorial from this folder:

```sh
easifem run CSRMatrix_tutorial_1.F90
```

The file `runner.toml` has the build options.

## The usual steps

1. Create the matrix with `Initiate`, with the number of rows and columns.
2. Set the pattern: call `SetSparsity(obj, row, col)` for each row. Then call
   `SetSparsity(obj)` once to finish.
3. Set or add the values with `Set` and `Add`.
4. Apply the boundary conditions with `ApplyDBC`.
5. Solve the system.
6. Release the memory with `DEALLOCATE`.

## Select a solver

| Matrix | Solver | Code in `TypeSolverNameOpt` |
| --- | --- | --- |
| Small, or many right-hand sides | `LinSolve`, the direct solver SuperLU | - |
| Symmetric positive definite | `CSRMatrix_CG` | `cg` |
| Symmetric, but not positive definite | `CSRMatrix_MINRES` | `minres` |
| Nonsymmetric | `CSRMatrix_GMRES`, `CSRMatrix_IDRS` or `CSRMatrix_BiCGStab` | `gmres`, `idrs`, `bicgstab` |

`CSRMatrixLinSolve` can call all the iterative solvers. Its documentation has
the full list.

`SetPrecondition` makes the preconditioner. The kind is a component of
`TypePrecondOpt`.

| Solver | Preconditioner |
| --- | --- |
| CG | `jacobi`, `ssor`, `ilu0`, `milu0`, `iluk` |
| MINRES | `jacobi` or `ssor`, with `isPositive=.TRUE.`. See [this test](../CSRMatrix_MINRES_test_1.F90) |
| The other solvers | all kinds, also `ilut`, `ilutp`, `ilud` and `iludp` |

## Common mistakes

- **No final call of `SetSparsity(obj)`.** The matrix has no values before this
  call.
- **An element outside the pattern.** `Set` and `Add` ignore it, without an error
  message.
- **`ApplyDBC` before the right-hand side is ready.** First subtract the product
  of the matrix and the given values from the right-hand side. See tutorial 3.
- **No check of the result.** The iterative solvers return the status in
  `ipar(1)`. It is 0 on success and negative on failure.
- **A wrong solution with status 0.** This is rare, but it can happen with BiCG,
  BiCGPivot, BiCGStab and TFQMR. Compute the residual to be sure, as in tutorial
  6. See [issue 1253](https://github.com/easifem/base/issues/1253).
- **Old factors.** `isFactored=.TRUE.` in `LinSolve` uses the factors of the last
  call. If the values of the matrix change, do not use it in the next call.

## More examples

The [examples folder](..) has at least one test for most routines, with the name
`<Routine>_test_<N>.F90`. The [Sparsekit
tutorials](../../../Sparsekit/examples/tutorials) show the lower-level routines
that work directly with the CSR arrays.
