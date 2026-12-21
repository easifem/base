# Arnoldi and Lanczos eigenvalue solvers

A modern Fortran port of the serial [ARPACK](https://github.com/opencollab/arpack-ng)
library. ARPACK finds a few eigenvalues and eigenvectors of large sparse
matrices with the implicitly restarted Arnoldi and Lanczos methods.

The code does not call ARPACK, and easifemBase does not need it.

## Goals

- **Same numerics.** Each routine was tested against the original ARPACK
  routine.
- **No hidden state.** ARPACK keeps its state in `SAVE` variables and `COMMON`
  blocks, so only one solve can run at a time. Here, each solve has its own
  object.
- **One source for both precisions.** The code uses `REAL(DFP)`, and
  easifemBase sets the kind. ARPACK has a separate copy per precision.
- **No `GOTO`.** `DO`, `SELECT CASE` and an explicit stage replace the jumps.

## Precision

Both precisions agree with ARPACK bit for bit when both codes have the same
compiler options. An easifemBase build in single precision is not tested yet.
The single precision check used only the base modules that this code needs.

## Name map

The first letter of an ARPACK name gives the type: `s` and `d` are real, `c`
and `z` are complex. The tables list the double precision names. The `s` or
`c` version maps to the same new name.

### Shared helpers

| ARPACK | New name | Module | What it does |
|---|---|---|---|
| `dsortr` | `SortRitz` | `RitzSortUtility` | Sorts a real vector and moves a second vector along with it |
| `dsesrt` | `SortRitzVectors` | `RitzSortUtility` | Sorts a real vector and moves the columns of a matrix along with it |
| `dsortc` | `SortRitzComplex` | `RitzSortUtility` | Sorts complex values stored as real and imaginary parts, and keeps conjugate pairs together |
| `zsortc` | `SortRitzComplex` | `RitzSortUtility` | Sorts a complex vector and moves a second vector along with it |
| `dgetv0`, `zgetv0` | `GetStartVector` | `ArnoldiBase_Method` | Makes the starting vector, and puts it in the range of the operator |
| `dstqrb` | `SymTridiagEigen` | `SymTridiagUtility` | Finds all eigenvalues of a symmetric tridiagonal matrix, and the last component of each eigenvector |

### Real symmetric solver

Module `SymLanczos_Method`, with the state in the type `SymLanczos_`.

| ARPACK | New name | What it does |
|---|---|---|
| `dsaupd` | `Iterate` | Main routine. The caller calls it repeatedly and applies the operator when asked |
| `dsaup2` | `RestartLoop` | Runs the restart iterations: extend, test convergence, select shifts, apply shifts. Private |
| `dsaitr` | `ExtendFactorization` | Adds steps to the Lanczos factorization. Private |
| `dseigt` | `GetRitzValues` | Finds the eigenvalues of the small tridiagonal matrix, and their error bounds |
| `dsgets` | `GetShifts` | Sorts the Ritz values and selects the unwanted ones as shifts |
| `dsconv` | `GetNumConverged` | Counts the Ritz values that have converged |
| `dsapps` | `ApplyShifts` | Applies the shifts, and compresses the factorization to the wanted size |
| `dseupd` | `GetEigenPairs` | Returns the eigenvalues, and on request the eigenvectors, after convergence |

### Real nonsymmetric solver

Module `Arnoldi_Method`, with the state in the type `Arnoldi_`.

| ARPACK | New name | What it does |
|---|---|---|
| `dnaupd` | `Iterate` | Main routine. The caller calls it repeatedly and applies the operator when asked |
| `dnaup2` | `RestartLoop` | Runs the restart iterations. Private |
| `dnaitr` | `ExtendFactorization` | Adds steps to the Arnoldi factorization. Private |
| `dneigh` | `GetRitzValues` | Finds the eigenvalues of the small Hessenberg matrix, and their error estimates |
| `dngets` | `GetShifts` | Sorts the Ritz values and selects the unwanted ones as shifts |
| `dnconv` | `GetNumConverged` | Counts the Ritz values that have converged |
| `dnapps` | `ApplyShifts` | Applies the shifts, and compresses the factorization to the wanted size |
| `dneupd` | `GetEigenPairs` | Returns the eigenvalues, and on request the eigenvectors, after convergence |

### Complex solver

Module `ComplexArnoldi_Method`, with the state in the type
`ComplexArnoldi_`.

| ARPACK | New name | What it does |
|---|---|---|
| `znaupd` | `Iterate` | Main routine, as for the real solver |
| `znaup2` | `RestartLoop` | Runs the restart iterations, and tests convergence itself. Private |
| `znaitr` | `ExtendFactorization` | Adds steps to the Arnoldi factorization. Private |
| `zneigh` | `GetRitzValues` | Finds the eigenvalues of the small Hessenberg matrix, and their error estimates |
| `zngets` | `GetShifts` | Sorts the Ritz values and selects the unwanted ones as shifts |
| `znapps` | `ApplyShifts` | Applies the shifts, and compresses the factorization to the wanted size |
| `zneupd` | `GetEigenPairs` | Returns the eigenvalues, and on request the eigenvectors, after convergence |

### Simple interface

This has no ARPACK counterpart.

| New name | Module | What it does |
|---|---|---|
| `Solve` | `ArnoldiSolve_Method` | Runs the loop around `Iterate`, for all three solvers. The caller gives procedures for the matrix products |

### Routines that are not ported

These need no routine of their own.

| ARPACK | Replacement | What it does |
|---|---|---|
| `zzdotc10`, `ccdotc10` | `DOT_PRODUCT` | Dot product with the first vector conjugated |
| `dstats`, `dstatn`, `zstatn` | `Initiate` | Reset the counters and timers |
| `stat.h` | Components of the solver type, such as `numOp` and `timeOp` | `COMMON` block for counters and timers. The timers of single routines are gone |
| `debug.h` | None | `COMMON` block for print levels. The components of the solver can be printed instead |
| `arscnd` | `CPU_TIME` | Reads the CPU time |
| `dvout`, `ivout`, `dmout`, `zvout`, `zmout` | `Display` of easifemBase | Print vectors and matrices, used only for debugging |
| `icopy`, `iset`, `iswap`, `icnteq` | Array syntax and intrinsics | Copy, set, swap and count integers |

## Example

This finds the four largest eigenvalues of a symmetric matrix. The solver never
sees the matrix, it only calls `applyA(x, y)`, which computes `y = A x`:

```fortran
USE ArnoldiSolve_Method, ONLY: Solve
USE ArnoldiTypes, ONLY: SymLanczos_
USE SymLanczos_Method, ONLY: GetEigenPairs
USE SymLanczos_Method, ONLY: Initiate

TYPE(SymLanczos_) :: obj

CALL Initiate(obj, n, 4, which="LA")
CALL Solve(obj, applyA=applyA)
CALL GetEigenPairs(obj, d, z, info=info)
```

For more control, write the loop yourself, as with ARPACK. The solver then asks
for each product:

```fortran
USE ArnoldiTypes, ONLY: opt => TypeArnoldiTaskOpt
USE SymLanczos_Method, ONLY: Iterate

DO
  CALL Iterate(obj, task)
  IF (task .EQ. opt%done) EXIT
  obj%workd(:, obj%iy) = MATMUL(A, obj%workd(:, obj%ix))
END DO
```

How the arguments of `dsaupd` map to the new code:

| ARPACK | New |
|---|---|
| `IDO` | `task`, with names in `TypeArnoldiTaskOpt` |
| `WORKD(IPNTR(1))`, `WORKD(IPNTR(2))` | `obj%workd(:, obj%ix)`, `obj%workd(:, obj%iy)` |
| `BMAT = 'G'` | `isGeneralized=.TRUE.`, the default in all modes except 1 |
| `IPARAM(1) = 0` | `isUserShift=.TRUE.` |
| `IPARAM(3)`, `IPARAM(7)` | `maxIter`, `mode` |
| `IPARAM(5)`, `IPARAM(9:11)` | `obj%numConverged`, `obj%numOp`, `obj%numB`, `obj%numReorth` |
| `INFO` on entry, `RESID` | `startVec` |
| `V`, `WORKL`, `LWORKL`, `LDV` | allocated by `Initiate` |

## Differences from ARPACK

- The random numbers start from the same seed in each solve. ARPACK goes on
  with the seed of the previous solve.
- `GetEigenPairs` of the symmetric solver always sorts the eigenvalues.
  `dseupd` does not, in modes 1 and 2 without eigenvectors.
- The error estimates of `GetEigenPairs` for a nonsymmetric problem with a
  complex shift contain the norm of the residual. `dneupd` forgets this factor.
- `HOWMNY = 'P'` of the `eupd` routines is not available.

## Tutorials

Start with tutorial 1. Each one is a small program that explains its steps and
shows the results.

| Tutorial | Topic |
|---|---|
| [1](examples/tutorials/Arnoldi_tutorial_1.F90) | Find the largest eigenvalues of a symmetric matrix |
| [2](examples/tutorials/Arnoldi_tutorial_2.F90) | Find the smallest eigenvalues with the shift-invert mode |
| [3](examples/tutorials/Arnoldi_tutorial_3.F90) | Find the lowest vibration modes of a bar, `K x = lambda M x` |
| [4](examples/tutorials/Arnoldi_tutorial_4.F90) | Write the loop around the solver yourself, and run two solves at the same time |
| [5](examples/tutorials/Arnoldi_tutorial_5.F90) | Find complex eigenvalues of a real nonsymmetric matrix |
| [6](examples/tutorials/Arnoldi_tutorial_6.F90) | Find eigenvalues of a complex matrix near a shift |
| [7](examples/tutorials/Arnoldi_tutorial_7.F90) | Control the accuracy and handle a solve that does not converge |
| [8](examples/tutorials/Arnoldi_tutorial_8.F90) | Use the solver with a `CSRMatrix_` |

```bash
cd src/modules/Arnoldi/examples/tutorials
easifem run Arnoldi_tutorial_1.F90
```

## Tests

The tests in `examples` compare the results with exact eigenvalues or with the
dense solvers of LAPACK. They also check the residuals and the counters. They do
not need ARPACK.

```bash
easifem install base --no-download
cd src/modules/Arnoldi/examples
easifem run SortRitz_test_1.F90
```

The tests that ran each routine side by side with ARPACK are kept outside
easifemBase, in the `modernArpack` project.

## License

The code is derived from ARPACK, which has a BSD license. [LICENSE](LICENSE) is
the original text, with all copyright notices. Keep it, and the ARPACK notice
at the top of each file.

The port is a part of easifemBase, which has the GNU General Public License,
version 3 or later.
