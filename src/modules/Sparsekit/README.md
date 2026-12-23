# Sparsekit in modern Fortran

This is the modern Fortran version of
[SPARSKIT 2](https://www-users.cse.umn.edu/~saad/software/SPARSKIT/), the
Fortran 77 library for sparse matrices by Yousef Saad and others. It has the 204
procedures of SPARSKIT and five new procedures. Of these 209 procedures, 171 are
public and 38 are private helpers.

The procedures are divided into nine modules, one for each category. The
module `Sparsekit` gives access to all of them.

- [What changed from the original](#what-changed-from-the-original)
- [Organization](#organization)
- [Procedures](#procedures)
- [Build and test](#build-and-test)
- [Moving from SPARSKIT](#moving-from-sparskit)
- [Changes in behaviour](#changes-in-behaviour)
- [Known limits and next steps](#known-limits-and-next-steps)
- [License](#license)

## What changed from the original

| Topic | SPARSKIT 2 | This version |
| --- | --- | --- |
| Language | Fortran 77, fixed form | Fortran 2018, free form, without `GO TO` |
| Structure | External procedures | Nine modules, with the code in submodules |
| Names | Short names, such as `amux` | Descriptive names, such as `CSRMatVec`. See [Renamed procedures](#renamed-procedures) |
| Arguments | Implicit interfaces | Explicit interfaces, and `INTENT` for every argument. The order did not change |
| Kinds | `real*8`, `integer` | `DFP`, `I4B` and `LGT` from `GlobalData` |
| Iterative solvers | One saved state for each solver | Optional `state` argument, so that several solves can run at once |
| Reports and messages | `write` statements | `Display` from `Display_Method`. The layout is different |
| Errors in the code | | Many are fixed. See [Changes in behaviour](#changes-in-behaviour) |
| Documentation | Comments in the code | FORD documentation for every public procedure |
| Tests | Example programs | At least one test for each public procedure, and 8 tutorials |

The numerical methods are the same. `CSRGetDiagonal2` is the only new procedure.
It extracts a diagonal without changing the matrix.

## Organization

`USE Sparsekit` gives all public procedures. Each module can also be used on
its own, for example `USE Sparsekit_MatvecMethods, ONLY: CSRMatVec`.

| Module | Contents | Public | Private | Uses |
| --- | --- | --- | --- | --- |
| [`Sparsekit_AlgebraMethods`](src/Sparsekit_AlgebraMethods.F90) | Sums and products of matrices | 11 | 0 | `Formats`, `Unary` |
| [`Sparsekit_FormatsMethods`](src/Sparsekit_FormatsMethods.F90) | Conversions between storage formats | 35 | 1 | `Unary` |
| [`Sparsekit_GraphMethods`](src/Sparsekit_GraphMethods.F90) | Colorings, partitions and connected components | 17 | 25 | `Formats`, `Unary` |
| [`Sparsekit_ILUMethods`](src/Sparsekit_ILUMethods.F90) | Incomplete LU factorizations | 10 | 1 | `Matvec` |
| [`Sparsekit_IOMethods`](src/Sparsekit_IOMethods.F90) | Reading, writing, plotting, and a statistics report | 12 | 1 | `Formats`, `Statistics`, `Unary` |
| [`Sparsekit_IterativeSolverMethods`](src/Sparsekit_IterativeSolverMethods.F90) | Iterative solvers and `SolverState_` | 11 | 9 | none |
| [`Sparsekit_MatvecMethods`](src/Sparsekit_MatvecMethods.F90) | Matrix-vector products and triangular solves | 17 | 0 | none |
| [`Sparsekit_StatisticsMethods`](src/Sparsekit_StatisticsMethods.F90) | Information on a matrix | 13 | 0 | `Formats`, `Unary` |
| [`Sparsekit_UnaryMethods`](src/Sparsekit_UnaryMethods.F90) | Operations on one matrix | 42 | 1 | `Algebra` |

The BLAS routines come from the module `F95_BLAS` of easifemBase. `Sparsekit` does
not export their names.

A module file declares each procedure as a separate module procedure
interface, and lists which are public. Every dummy argument declares
`INTENT(IN)`, `INTENT(OUT)` or `INTENT(INOUT)`. The module files contain no
numerical code.

The code is in submodules, in
[`src/submodules/Sparsekit/src`](../../submodules/Sparsekit/src). The file name
is the module name, `@` and the submodule name. For example, `Sparsekit_MatvecMethods@Methods.F90` contains
`SUBMODULE(Sparsekit_MatvecMethods) Methods`, implemented with
`MODULE PROCEDURE CSRMatVec`, `MODULE PROCEDURE CSRTransposeMatVec`, and so on.
Dummy arguments and function results are declared once, in the module.
Two modules have more than one submodule:

- `Sparsekit_GraphMethods` has `ColoringMethods`, `PartitionMethods` and
  `ConnectedComponentMethods`.
- `Sparsekit_IOMethods` has `Methods`, and `ReportMethods` for `CSCDisplayInfo`.

The `Algebra`, `Formats` and `Unary` modules call each other in a circle.
Fortran does not allow modules to `USE` each other in a circle. The `USE`
lines for other categories are therefore in the submodules, and the modules
only use `GlobalData`.

The files are listed in [`CMakeLists.txt`](CMakeLists.txt) for the modules, and in
[`CMakeLists.txt`](../../submodules/Sparsekit/CMakeLists.txt) for the submodules.

### Kinds and style

The kinds come from `GlobalData`. The library uses them for every declaration,
except the default `REAL` used by the plots in `PlotPostScript` and `PlotPic`:

| Kind | Default value |
| --- | --- |
| `DFP` | `REAL64` |
| `I4B` | `INT32` |
| `LGT` | `KIND(.TRUE.)` |

`Sparsekit` does not export the kinds. Take them from `GlobalData`.

The code follows the EASIFEM style: uppercase keywords, one name per `PUBLIC`
line, and code lines of at most 78 characters. The procedures have new names.
Nearly all arguments keep their SPARSKIT names.

### Argument intents

Intents were derived from the code and checked by the compiler:

- `INTENT(IN)`: arguments that are never modified. The compiler rejects any
  definition of them, directly or by passing them on.
- `INTENT(OUT)`: arguments written before any read on every path. For
  scalars, the first reference is an unconditional assignment made before any
  `return`. For arrays, the first reference is either a whole-array
  assignment or an element write, inside `do` loops only, whose subscripts
  are made from the loop variables.
- `INTENT(INOUT)`: everything else. This includes workspace that SPARSKIT
  expects the caller to initialize, reverse-communication arguments, and the
  outputs of routines documented to work in place.

SPARSKIT lets many routines run in place, with outputs given the same arrays
as inputs (for example, `ao, jao, iao` the same as `a, ja, ia` in `CSRPermuteColumns`,
`CSRGetLower` or `CSRToCOO`). The outputs of those routines stay `INTENT(INOUT)`.
Strictly, such aliasing does not conform to the Fortran standard. The result can
be wrong for some routines, for example with the compiler option `-O3`. The
documentation of these routines has a note. Pass separate arrays to be safe.

### Reentrant iterative solvers

`CG`, `PCG`, `MINRES`, `CGNR`, `BiCG`, `BiCGStab`, `IDRS`, `TFQMR`, `FOM`,
`GMRES`, `DQGMRES`, `FGMRES` and `BiCGPivot` use reverse communication, so their
local state must survive between calls. Each solver accepts an optional last
argument for it:

```fortran
TYPE(SolverState_) :: state
DO
  CALL GMRES(n, rhs, sol, ipar, fpar, w, state)
  IF (ipar(1) .LE. 0) EXIT
  ! ... answer the request in ipar(1) ...
END DO
```

With `state`, a solve is independent of every other solve. Several solves
can be interleaved, nested, or run on different OpenMP threads, provided
each has its own `state`, `ipar`, `fpar` and `w`. Without `state`, the
solver keeps one shared copy, as SPARSKIT always did. Existing calls are
unchanged, but they are not reentrant. A new solve (`ipar(1) = 0`) does not
need a fresh `state`.

## Procedures

Formats are abbreviated as in SPARSKIT: CSR is compressed sparse row, CSC
compressed sparse column and MSR modified sparse row. All public procedures have
FORD docblocks on their interfaces in the module files.
Procedures are subroutines unless marked as functions.

### Public procedures (171)

These are available with `USE Sparsekit`. The module also exports the type
`SolverState_`.

#### Sums and products of sparse matrices ([`Sparsekit_AlgebraMethods`](src/Sparsekit_AlgebraMethods.F90))

| Procedure | What it does |
| --- | --- |
| `CSRMatMul` | Computes `C = A*B` |
| `CSRAdd` | Computes `C = A + B` |
| `CSRAddSorted` | Computes `C = A + B` for matrices with sorted rows |
| `CSRAddScaled` | Computes `C = A + s*B` |
| `CSRAddScaledSorted` | Computes `C = A + s*B` for matrices with sorted rows |
| `CSRAddTranspose` | Computes `C = A + transpose(B)` or `C = A - transpose(B)` |
| `CSRAddScaledTranspose` | Computes `C = A + s*transpose(B)` |
| `CSRScaleRows` | Computes `B = Diag*A` (scales rows) |
| `CSRScaleColumns` | Computes `B = A*Diag` (scales columns) |
| `CSRShiftDiagonal` | Computes `A = A + s*I` in place |
| `CSRAddDiagonal` | Computes `B = A + Diag` |

#### Matrix-vector products and triangular solves ([`Sparsekit_MatvecMethods`](src/Sparsekit_MatvecMethods.F90))

| Procedure | What it does |
| --- | --- |
| `CSRMatVec` | `y = A*x`, CSR format |
| `MSRMatVec` | `y = A*x`, MSR format |
| `CSRTransposeMatVec` | `y = transpose(A)*x`, CSR format |
| `CSRRectTransposeMatVec` | `y = transpose(A)*x`, CSR format, rectangular `A` |
| `ELLMatVec` | `y = A*x`, Ellpack/Itpack (ELL) format |
| `DIAMatVec` | `y = A*x`, diagonal (DIA) format |
| `JADMatVec` | `y = A*x`, jagged diagonal (JAD) format |
| `VBRMatVec` | `y = A*x`, variable block row (VBR) format |
| `CSRUnitLowerSolve` | Solves a unit lower triangular system, CSR format |
| `MSRLowerSolve` | Solves a lower triangular system, MSR format |
| `CSCUnitLowerSolve` | Solves a unit lower triangular system, CSC format |
| `MSCLowerSolve` | Solves a lower triangular system, MSC format |
| `MSRLevelLowerSolve` | Solves a lower triangular system with level scheduling, MSR format |
| `CSRUnitUpperSolve` | Solves a unit upper triangular system, CSR format |
| `MSRUpperSolve` | Solves an upper triangular system, MSR format |
| `CSCUnitUpperSolve` | Solves a unit upper triangular system, CSC format |
| `MSCUpperSolve` | Solves an upper triangular system, MSC format |

#### Conversions between storage formats ([`Sparsekit_FormatsMethods`](src/Sparsekit_FormatsMethods.F90))

| Procedure | What it does |
| --- | --- |
| `CSRToDense` | CSR to dense |
| `DenseToCSR` | Dense to CSR |
| `COOToCSR` | Coordinate (COO) to CSR |
| `COOToCSRInPlace` | COO to CSR, in place |
| `CSRToCOO` | CSR to COO |
| `CSRToSSR` | CSR to symmetric sparse row (SSR) |
| `SSRToCSR` | SSR to CSR |
| `SSRToCSRBasic` | SSR to CSR; older variant of `SSRToCSR` |
| `CSRToELL` | CSR to ELL |
| `ELLToCSR` | ELL to CSR |
| `CSRToMSR` | CSR to modified sparse row (MSR) |
| `MSRToCSR` | MSR to CSR |
| `CSRToCSC` | CSR to CSC (transposes a square matrix) |
| `CSRRectToCSC` | CSR to CSC for rectangular matrices |
| `CSRToLNK` | CSR to linked list |
| `LNKToCSR` | Linked list to CSR |
| `CSRToDIA` | CSR to diagonal (DIA) |
| `DIAToCSR` | DIA to CSR |
| `BSRToCSR` | Block sparse row (BSR) to CSR |
| `CSRToBSR` | CSR to BSR |
| `CSRToBND` | CSR to LINPACK-style banded |
| `BNDToCSR` | LINPACK-style banded to CSR |
| `CSRToSSK` | CSR to symmetric skyline |
| `SSKToSSR` | Symmetric skyline to SSR |
| `CSRToJAD` | CSR to jagged diagonal (JAD) |
| `JADToCSR` | JAD to CSR |
| `COOToELL` | COO to ELL |
| `COOToELLChecked` | COO to ELL; alternative to `COOToELL` |
| `CSRToUSS` | CSR to unsymmetric sparse skyline (USS) |
| `USSToCSR` | USS to CSR |
| `CSRToSSS` | CSR to symmetric sparse skyline (SSS) |
| `SSSToCSR` | SSS to CSR |
| `CSRToVBR` | CSR to variable block row (VBR) |
| `VBRToCSR` | VBR to CSR |
| `CSRIsSorted` | Checks whether the column indices of each CSR row are sorted |

#### Operations on one matrix ([`Sparsekit_UnaryMethods`](src/Sparsekit_UnaryMethods.F90))

| Procedure | What it does |
| --- | --- |
| `CSRGetSubmatrix` | Extracts a submatrix |
| `CSRFilter` | Drops small elements, CSR format |
| `MSRFilter` | Drops small elements, MSR format |
| `CSRSort` | Sorts the elements of each row by column index |
| `CSRCleanUp` | Removes duplicate and zero entries and optionally sorts the rows |
| `CSRCopy` | Copies a CSR matrix |
| `MSRCopy` | Copies an MSR matrix |
| `CSRGetElement` | Returns the element `a(i,j)` (function) |
| `CSRGetDiagonal` | Extracts a given diagonal, and can remove it from the matrix |
| `CSRGetDiagonal2` | Extracts a given diagonal from a read-only matrix; new, not in SPARSKIT |
| `CSRTransposeInPlace` | Transposes in place |
| `CSRGetLower` | Extracts the lower triangular part |
| `CSRGetUpper` | Extracts the upper triangular part |
| `CSRGetLowerLevels` | Finds the level-scheduling structure of a lower triangular matrix |
| `CSRApplyMask` | Extracts the elements of `A` selected by a mask matrix |
| `CSRPermuteRows` | Permutes the rows |
| `CSRPermuteColumns` | Permutes the columns |
| `CSRPermute` | Permutes the rows and columns |
| `CSRGetRowsAt` | Extracts arbitrary rows in a given order |
| `CSRGetRowsPermuteColumns` | Extracts arbitrary rows and permutes the columns |
| `MSRPermute` | Permutes rows and columns symmetrically, MSR format |
| `PermuteRealVector` | Permutes a real vector in place |
| `PermuteIntVector` | Permutes an integer vector in place |
| `CSRGetRowMaxAbs` | Finds the largest magnitude in each row, with the sign of the diagonal |
| `CSRGetDiagonalPositions` | Finds the positions of the diagonal elements |
| `CSRDivideRows` | Scales the rows by a given diagonal, by the largest element or by the 2-norm |
| `CSRSplitBlockDiagonal` | Extracts the main diagonal blocks |
| `CSRGetLowerUpperBandwidth` | Returns the lower and upper bandwidths |
| `CSRGetBlockSize` | Finds the block size of a block-structured matrix |
| `CSRGetDiagonalInfo` | Counts the nonzeros on each diagonal |
| `CSRMatMulCount` | Counts the nonzeros in each row of `A*B`, and in total |
| `CSRAddCount` | Counts the nonzeros in each row of `A + B`, and in total |
| `CSRGetRowNorms` | Computes the norms of the rows |
| `CSRGetColumnNorms` | Computes the norms of the columns |
| `CSRNormalizeRows` | Scales the rows to unit norm |
| `CSRNormalizeColumns` | Scales the columns to unit norm |
| `CSRAddBlock` | Adds a matrix into a block of another matrix |
| `CSRGetUpperStart` | Finds the first element of each row in the upper triangular part |
| `CSRGetRows` | Extracts given rows |
| `CSRGetBlockRows` | Finds a block row partitioning |
| `CSRGetBlockColumns` | Finds a block column partitioning |
| `MergeBlockPartitions` | Merges row and column partitionings into one |

#### Incomplete factorizations and preconditioned solves ([`Sparsekit_ILUMethods`](src/Sparsekit_ILUMethods.F90))

| Procedure | What it does |
| --- | --- |
| `ILUT` | ILU with dual truncation (drop tolerance and fill limit) |
| `ILUTP` | `ILUT` with column pivoting |
| `ILUD` | ILU with single dropping and diagonal compensation |
| `ILUDP` | `ILUD` with column pivoting |
| `ILUK` | ILU with level-of-fill `k` |
| `ILU0` | ILU(0): no fill-in |
| `MILU0` | Modified ILU(0) |
| `ILUGMRES` | GMRES solver preconditioned by one of these factorizations |
| `LUSolve` | Solves `L*U*x = y` |
| `LUTransposeSolve` | Solves `transpose(L*U)*x = y` |

#### Reverse-communication iterative solvers ([`Sparsekit_IterativeSolverMethods`](src/Sparsekit_IterativeSolverMethods.F90))

| Procedure | What it does |
| --- | --- |
| `CG` | Conjugate gradient |
| `PCG` | Conjugate gradient with a symmetric positive definite preconditioner |
| `MINRES` | Minimum residual method for symmetric indefinite systems |
| `CGNR` | Conjugate gradient on the normal residual equations |
| `BiCG` | Bi-conjugate gradient |
| `BiCGPivot` | Bi-conjugate gradient with partial pivoting |
| `BiCGStab` | Stabilized bi-conjugate gradient |
| `IDRS` | Induced dimension reduction method IDR(s) |
| `TFQMR` | Transpose-free quasi-minimum residual |
| `FOM` | Full orthogonalization method |
| `GMRES` | Generalized minimum residual |
| `FGMRES` | Flexible GMRES |
| `DQGMRES` | Direct quasi-GMRES |

#### Matrix statistics ([`Sparsekit_StatisticsMethods`](src/Sparsekit_StatisticsMethods.F90))

| Procedure | What it does |
| --- | --- |
| `CSRGetBandwidth` | Computes the lower, upper, maximum and average bandwidths |
| `CSCGetRowColumnLengths` | Finds the longest and shortest rows and columns, and counts the empty ones |
| `CSCGetDiagonalDominance` | Computes the percentage of diagonally dominant rows and columns |
| `CSRGetFrobeniusNorm` | Computes the Frobenius norm |
| `CSRGetSymmetry` | Measures symmetry: norms of the symmetric and nonsymmetric parts, and matching elements |
| `CSRGetDiagonalDistance` | Computes the average distance of elements from the diagonal, and its deviation |
| `CSCGetSkylineSize` | Counts the elements in the skyline |
| `CSRGetDiagonalCounts` | Counts the elements on each diagonal |
| `CSRGetBandPart` | Finds the bandwidth that contains a given percentage of the elements |
| `GetImportantDiagonals` | Finds the most important diagonals |
| `CSCGetTriangleCounts` | Counts the elements in the lower part, upper part and main diagonal |
| `CSCGetAverageColumnLength` | Computes the average number of nonzeros per column, and its deviation |
| `VBRDisplayInfo` | Prints information on a VBR matrix |

#### Statistics report ([`Sparsekit_IOMethods`](src/Sparsekit_IOMethods.F90))

| Procedure | What it does |
| --- | --- |
| `CSCDisplayInfo` | Writes a report of matrix statistics to a unit |

#### Reading, writing and plotting ([`Sparsekit_IOMethods`](src/Sparsekit_IOMethods.F90))

| Procedure | What it does |
| --- | --- |
| `CSCReadHarwellBoeing` | Reads a Harwell-Boeing file |
| `CSCWriteHarwellBoeing` | Writes a Harwell-Boeing file |
| `CSRDisplay` | Prints rows in a simple form, for debugging |
| `PlotPostScript` | Writes a PostScript plot of the nonzero pattern |
| `PlotPic` | Writes a `pic` plot of the nonzero pattern |
| `WriteSMMS` | Writes a matrix in SMMS coordinate format |
| `CSRReadSMMS` | Reads a matrix in SMMS coordinate format |
| `CSRReadText` | Reads a CSR matrix in simplified Harwell-Boeing format |
| `CSRWriteText` | Writes a CSR matrix in simplified Harwell-Boeing format |
| `CSRWriteBinary` | Writes a CSR matrix unformatted |
| `CSRReadBinary` | Reads a CSR matrix unformatted |

#### Coloring and independent set orderings ([`Sparsekit_GraphMethods`](src/Sparsekit_GraphMethods.F90))

| Procedure | What it does |
| --- | --- |
| `GetMulticolorOrdering` | Multicolor ordering by a greedy algorithm |
| `GetIndependentSet` | Independent set ordering by a greedy algorithm |
| `GetIndependentSetByDegree` | Independent set ordering, visiting nodes by minimum degree |
| `GetIndependentSetMinDegree` | Independent set ordering with local minimization |
| `GetIndependentSetVertexCover` | Independent set ordering by vertex cover |
| `GetIndependentSetRandom` | Independent set ordering, visiting nodes at random |
| `GetRandomPermutation` | Generates a pseudo-random permutation |

#### Connected components ([`Sparsekit_GraphMethods`](src/Sparsekit_GraphMethods.F90))

| Procedure | What it does |
| --- | --- |
| `CSRPermuteConnectedComponents` | Permutes a matrix to one diagonal block for each connected component |
| `CSRGetConnectedComponents` | Finds the connected components |

#### Graph partitioning and level sets ([`Sparsekit_GraphMethods`](src/Sparsekit_GraphMethods.F90))

| Procedure | What it does |
| --- | --- |
| `PartitionByLevelSets` | Partitions a graph into stripes in two directions |
| `PartitionByDissection` | Partitions a graph by recursive dissection |
| `PartitionByCentersTwoWay` | Partitions by expanding from the centers of `PartitionByLevelSets` domains |
| `PartitionByCenters` | Partitions by expanding from the centers of `PartitionByDissection` domains |
| `GetLevelSets` | Breadth-first search; returns the level sets |
| `GetCuthillMcKeeOrdering` | Cuthill-McKee ordering, sorted by degree |
| `CutLevelSets` | Partitions a graph into stripes of consecutive level sets |
| `GetPeripheralNode` | Finds a pseudo-peripheral node and its level sets |
| `ReversePermutation` | Reverses a permutation in place |

### Private procedures (38)

These are building blocks of the public procedures. They cannot be imported
with `USE Sparsekit`.

| Procedure | File | What it does |
| --- | --- | --- |
| `InitiateSolver` | `Sparsekit_IterativeSolverMethods` | Checks parameters and initializes a solver |
| `IsBreakdown` | `Sparsekit_IterativeSolverMethods` | Tests for breakdown: a zero or invalid number (function) |
| `IsConverged` | `Sparsekit_IterativeSolverMethods` | Tests the stopping criteria (function) |
| `FinalizeSolver` | `Sparsekit_IterativeSolverMethods` | Sets the final status and updates the solution before a solver returns |
| `GramSchmidt` | `Sparsekit_IterativeSolverMethods` | Modified Gram-Schmidt with selective reorthogonalization |
| `GivensRotation` | `Sparsekit_IterativeSolverMethods` | Generates and applies a Givens rotation |
| `UpdateLU` | `Sparsekit_IterativeSolverMethods` | One step of LU factorization of a banded Hessenberg matrix, for `BiCGPivot` |
| `UpdateDirection` | `Sparsekit_IterativeSolverMethods` | Updates the search directions of `BiCGPivot` |
| `DotProduct` | `Sparsekit_IterativeSolverMethods` | Dot product used by the solvers (function) |
| `HeapSort` | `Sparsekit_GraphMethods` | Heap sort of keys with their permutation arrays |
| `FixMinHeap` | `Sparsekit_GraphMethods` | Fills a vacant position in a min-heap |
| `FixMaxHeap` | `Sparsekit_GraphMethods` | Fills a vacant position in a max-heap |
| `InsertMinHeap` | `Sparsekit_GraphMethods` | Inserts a key into a min-heap |
| `InsertMaxHeap` | `Sparsekit_GraphMethods` | Inserts a key into a max-heap; not called by any routine |
| `SwapHeapItems` | `Sparsekit_GraphMethods` | Swaps two heap entries |
| `MoveBackMinHeap` | `Sparsekit_GraphMethods` | Moves the first key of a min-heap to the back |
| `MoveBackMaxHeap` | `Sparsekit_GraphMethods` | Moves the first key of a max-heap to the back |
| `RelabelComponent` | `Sparsekit_GraphMethods` | Relabels the nodes of one component as another and counts them; not called by any routine |
| `AppendComponent` | `Sparsekit_GraphMethods` | Relabels the nodes of one component and adds them to the permutation; not called by any routine |
| `GetBlockComponents` | `Sparsekit_GraphMethods` | Finds the components of a block diagonal matrix, block by block |
| `CopyIntVector` | `Sparsekit_GraphMethods` | Copies an integer vector |
| `ComposePermutation` | `Sparsekit_GraphMethods` | Composes two permutations |
| `InvertPermutation` | `Sparsekit_GraphMethods` | Inverts a permutation |
| `SetIdentityPermutation` | `Sparsekit_GraphMethods` | Sets an integer vector to the identity permutation |
| `ZeroIntVector` | `Sparsekit_GraphMethods` | Sets an integer vector to zero |
| `ScaleShiftIntVector` | `Sparsekit_GraphMethods` | Computes `ia = alpha + beta*ia` for an integer vector |
| `AddLevelSet` | `Sparsekit_GraphMethods` | Adds one level set, for `GetLevelSets` |
| `AddNodeToDomain` | `Sparsekit_GraphMethods` | Adds a node to a domain's linked list, for `GrowDomains` |
| `GetDomainCenter` | `Sparsekit_GraphMethods` | Finds an approximate center of a subgraph |
| `GetDomainsFromLists` | `Sparsekit_GraphMethods` | Builds the domains from the lists made by `GrowDomains` |
| `GrowDomains` | `Sparsekit_GraphMethods` | Grows domains from their centers, level by level |
| `GetSmallestDomain` | `Sparsekit_GraphMethods` | Finds the smallest domain (function) |
| `GetMaskedDegree` | `Sparsekit_GraphMethods` | Counts the neighbours of a node that have a given mask (function) |
| `CutLevels` | `Sparsekit_GraphMethods` | Simple one-way partitioning by level sets; not called by any routine |
| `CountingSortDescending` | `Sparsekit_FormatsMethods` | Sorts integers in descending order by counting, for `CSRToJAD` |
| `QuickSplit` | `Sparsekit_ILUMethods` | Separates the largest elements of a vector, for `ILUT` and `ILUTP` |
| `GetTrimmedLength` | `Sparsekit_IOMethods` | Length of a string without trailing blanks (function), for `PlotPostScript` |
| `CSRCheckBlockSize` | `Sparsekit_UnaryMethods` | Checks whether a given number is the block size, for `CSRGetBlockSize` |

SPARSKIT let users replace `distdot` with a parallel dot product at link time.
It is now `DotProduct`. A module procedure cannot be replaced in this way, so
edit `DotProduct` in
`Sparsekit_IterativeSolverMethods@Methods.F90` instead.

## Build and test

This module is a part of easifemBase. Build and install it with base:

```sh
easifem install base --no-download
```

The BLAS library is needed. The [`README.md`](../../../README.md) of base lists the
other requirements.

The tests are in [`examples`](examples). Each public procedure has a test
`<Procedure>_test_1.F90`, and its documentation has a link to it. Run a test from the
`examples` folder:

```sh
easifem run CSRMatVec_test_1.F90
```

Six larger tests cover many procedures together:

| Test | Covers |
| --- | --- |
| [`Sparsekit_test_1`](examples/Sparsekit_test_1.F90) | conversions, products, ILU factorizations and all ten solvers in every preconditioning mode, graph routines, I/O |
| [`Sparsekit_test_2`](examples/Sparsekit_test_2.F90) | permutations, filters, factorizations, error paths, components |
| [`Sparsekit_test_3`](examples/Sparsekit_test_3.F90) | dense-reference checks of the DIA, BSR, banded, skyline, SSR, USS, SSS, VBR, linked-list, ELL and JAD formats, all nine triangular solves, extraction, masking, permutation, scaling, and sum and product routines; graph partitioners; PostScript plots |
| [`Sparsekit_test_4`](examples/Sparsekit_test_4.F90) | procedure pointers and procedure arguments |
| [`Sparsekit_test_5`](examples/Sparsekit_test_5.F90) | each solver run on two systems interleaved, each with its own `SolverState_`, compared bit-for-bit with separate runs |
| [`Sparsekit_test_6`](examples/Sparsekit_test_6.F90) | each solver with an exact guess, exact solutions after a few steps, breakdowns, every convergence test, and all 2 x 2 matrices with elements -1, 0 and 1 |

### Tutorials

| Tutorial | Topic |
| --- | --- |
| [1](examples/tutorials/Sparsekit_tutorial_1.F90) | Store a matrix in CSR format and display it |
| [2](examples/tutorials/Sparsekit_tutorial_2.F90) | Build a CSR matrix from COO entries, then sort and clean it |
| [3](examples/tutorials/Sparsekit_tutorial_3.F90) | Convert a matrix between CSR, CSC, MSR and ELL |
| [4](examples/tutorials/Sparsekit_tutorial_4.F90) | Matrix-vector products and triangular solves |
| [5](examples/tutorials/Sparsekit_tutorial_5.F90) | Add, multiply and scale matrices |
| [6](examples/tutorials/Sparsekit_tutorial_6.F90) | Solve a linear system with CG and GMRES |
| [7](examples/tutorials/Sparsekit_tutorial_7.F90) | Use ILUT as a preconditioner for GMRES |
| [8](examples/tutorials/Sparsekit_tutorial_8.F90) | Reorder a matrix with level sets to reduce the bandwidth |

## Moving from SPARSKIT

```fortran
PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Display_Method, ONLY: Display
USE Sparsekit, ONLY: CSRMatVec
IMPLICIT NONE
REAL(DFP) :: a(3) = [2.0_DFP, -1.0_DFP, 3.0_DFP]
REAL(DFP) :: x(2) = [1.0_DFP, 2.0_DFP]
REAL(DFP) :: y(2)
INTEGER(I4B) :: ja(3) = [1, 2, 2]
INTEGER(I4B) :: ia(3) = [1, 3, 4]

CALL CSRMatVec(2, x, y, a, ja, ia)
CALL Display(y, "y: ") ! y = [0, 6]
END PROGRAM main
```

These are module procedures, so their compiled symbols differ from the
external procedures of the Fortran 77 library. Add `USE Sparsekit, ONLY: ...`
where callers relied on `EXTERNAL` declarations or implicit interfaces, use the
new names, and compile the callers again.

The explicit intents can reject calls that previously compiled. Two examples:

- Passing a constant or expression where the routine writes the argument. For
  example, `CSRTransposeInPlace` updates `ncol`, and `PermuteRealVector` and
  `PermuteIntVector` modify `perm` temporarily.
- Passing an integer work array where a `LOGICAL` one is declared, as in the
  `iw` argument of `CSRApplyMask`.

### Renamed procedures

The procedures of these modules have new names. The old names do not exist any
more. The order of the arguments did not change.

#### `Sparsekit_MatvecMethods`

| SPARSKIT name | New name |
| --- | --- |
| `amux` | `CSRMatVec` |
| `amuxms` | `MSRMatVec` |
| `atmux` | `CSRTransposeMatVec` |
| `atmuxr` | `CSRRectTransposeMatVec` |
| `amuxe` | `ELLMatVec` |
| `amuxd` | `DIAMatVec` |
| `amuxj` | `JADMatVec` |
| `vbrmv` | `VBRMatVec` |
| `lsol` | `CSRUnitLowerSolve` |
| `ldsol` | `MSRLowerSolve` |
| `lsolc` | `CSCUnitLowerSolve` |
| `ldsolc` | `MSCLowerSolve` |
| `ldsoll` | `MSRLevelLowerSolve` |
| `usol` | `CSRUnitUpperSolve` |
| `udsol` | `MSRUpperSolve` |
| `usolc` | `CSCUnitUpperSolve` |
| `udsolc` | `MSCUpperSolve` |

#### `Sparsekit_ILUMethods`

| SPARSKIT name | New name |
| --- | --- |
| `ilut` | `ILUT` |
| `ilutp` | `ILUTP` |
| `ilud` | `ILUD` |
| `iludp` | `ILUDP` |
| `iluk` | `ILUK` |
| `ilu0` | `ILU0` |
| `milu0` | `MILU0` |
| `pgmres` | `ILUGMRES` |
| `lusol` | `LUSolve` |
| `lutsol` | `LUTransposeSolve` |
| `qsplit` | `QuickSplit` |

#### `Sparsekit_IterativeSolverMethods`

| SPARSKIT name | New name |
| --- | --- |
| `cg` | `CG` |
| `cgnr` | `CGNR` |
| `bcg` | `BiCG` |
| `bcgstab` | `BiCGStab` |
| `dbcg` | `BiCGPivot` |
| `tfqmr` | `TFQMR` |
| `fom` | `FOM` |
| `gmres` | `GMRES` |
| `fgmres` | `FGMRES` |
| `dqgmres` | `DQGMRES` |
| `solver_state` | `SolverState_` |
| `bisinit` | `InitiateSolver` |
| `tidycg` | `FinalizeSolver` |
| `stopbis` | `IsConverged` |
| `brkdn` | `IsBreakdown` |
| `mgsro` | `GramSchmidt` |
| `givens` | `GivensRotation` |
| `implu` | `UpdateLU` |
| `uppdir` | `UpdateDirection` |
| `distdot` | `DotProduct` |

#### `Sparsekit_AlgebraMethods`

| SPARSKIT name | New name |
| --- | --- |
| `amub` | `CSRMatMul` |
| `aplb` | `CSRAdd` |
| `aplb1` | `CSRAddSorted` |
| `aplsb` | `CSRAddScaled` |
| `aplsb1` | `CSRAddScaledSorted` |
| `apmbt` | `CSRAddTranspose` |
| `aplsbt` | `CSRAddScaledTranspose` |
| `diamua` | `CSRScaleRows` |
| `amudia` | `CSRScaleColumns` |
| `apldia` | `CSRAddDiagonal` |
| `aplsca` | `CSRShiftDiagonal` |

#### `Sparsekit_StatisticsMethods`

| SPARSKIT name | New name |
| --- | --- |
| `bandwidth` | `CSRGetBandwidth` |
| `frobnorm` | `CSRGetFrobeniusNorm` |
| `ansym` | `CSRGetSymmetry` |
| `distaij` | `CSRGetDiagonalDistance` |
| `distdiag` | `CSRGetDiagonalCounts` |
| `bandpart` | `CSRGetBandPart` |
| `nonz` | `CSCGetRowColumnLengths` |
| `diag_domi` | `CSCGetDiagonalDominance` |
| `skyline` | `CSCGetSkylineSize` |
| `nonz_lud` | `CSCGetTriangleCounts` |
| `avnz_col` | `CSCGetAverageColumnLength` |
| `n_imp_diag` | `GetImportantDiagonals` |
| `vbrinfo` | `VBRDisplayInfo` |

#### `Sparsekit_FormatsMethods`

| SPARSKIT name | New name |
| --- | --- |
| `csrdns` | `CSRToDense` |
| `dnscsr` | `DenseToCSR` |
| `coocsr` | `COOToCSR` |
| `coicsr` | `COOToCSRInPlace` |
| `csrcoo` | `CSRToCOO` |
| `csrssr` | `CSRToSSR` |
| `ssrcsr` | `SSRToCSR` |
| `xssrcsr` | `SSRToCSRBasic` |
| `csrell` | `CSRToELL` |
| `ellcsr` | `ELLToCSR` |
| `csrmsr` | `CSRToMSR` |
| `msrcsr` | `MSRToCSR` |
| `csrcsc` | `CSRToCSC` |
| `csrcsc2` | `CSRRectToCSC` |
| `csrlnk` | `CSRToLNK` |
| `lnkcsr` | `LNKToCSR` |
| `csrdia` | `CSRToDIA` |
| `diacsr` | `DIAToCSR` |
| `bsrcsr` | `BSRToCSR` |
| `csrbsr` | `CSRToBSR` |
| `csrbnd` | `CSRToBND` |
| `bndcsr` | `BNDToCSR` |
| `csrssk` | `CSRToSSK` |
| `sskssr` | `SSKToSSR` |
| `csrjad` | `CSRToJAD` |
| `jadcsr` | `JADToCSR` |
| `cooell` | `COOToELL` |
| `xcooell` | `COOToELLChecked` |
| `csruss` | `CSRToUSS` |
| `usscsr` | `USSToCSR` |
| `csrsss` | `CSRToSSS` |
| `ssscsr` | `SSSToCSR` |
| `csrvbr` | `CSRToVBR` |
| `vbrcsr` | `VBRToCSR` |
| `csorted` | `CSRIsSorted` |
| `dcsort` | `CountingSortDescending` |

#### `Sparsekit_UnaryMethods`

| SPARSKIT name | New name |
| --- | --- |
| `submat` | `CSRGetSubmatrix` |
| `getelm` | `CSRGetElement` |
| `getdia` | `CSRGetDiagonal` |
| `getl` | `CSRGetLower` |
| `getu` | `CSRGetUpper` |
| `amask` | `CSRApplyMask` |
| `xtrows` | `CSRGetRows` |
| `extbdg` | `CSRSplitBlockDiagonal` |
| `copmat` | `CSRCopy` |
| `msrcop` | `MSRCopy` |
| `filter` | `CSRFilter` |
| `filterm` | `MSRFilter` |
| `csort` | `CSRSort` |
| `clncsr` | `CSRCleanUp` |
| `transp` | `CSRTransposeInPlace` |
| `addblk` | `CSRAddBlock` |
| `rperm` | `CSRPermuteRows` |
| `cperm` | `CSRPermuteColumns` |
| `dperm` | `CSRPermute` |
| `dperm1` | `CSRGetRowsAt` |
| `dperm2` | `CSRGetRowsPermuteColumns` |
| `dmperm` | `MSRPermute` |
| `dvperm` | `PermuteRealVector` |
| `ivperm` | `PermuteIntVector` |
| `rnrms` | `CSRGetRowNorms` |
| `cnrms` | `CSRGetColumnNorms` |
| `roscal` | `CSRNormalizeRows` |
| `coscal` | `CSRNormalizeColumns` |
| `dscaldg` | `CSRDivideRows` |
| `retmx` | `CSRGetRowMaxAbs` |
| `diapos` | `CSRGetDiagonalPositions` |
| `get1up` | `CSRGetUpperStart` |
| `getbwd` | `CSRGetLowerUpperBandwidth` |
| `infdia` | `CSRGetDiagonalInfo` |
| `levels` | `CSRGetLowerLevels` |
| `amubdg` | `CSRMatMulCount` |
| `aplbdg` | `CSRAddCount` |
| `blkfnd` | `CSRGetBlockSize` |
| `blkchk` | `CSRCheckBlockSize` |
| `csrkvstr` | `CSRGetBlockRows` |
| `csrkvstc` | `CSRGetBlockColumns` |
| `kvstmerge` | `MergeBlockPartitions` |

#### `Sparsekit_GraphMethods`

| SPARSKIT name | New name |
| --- | --- |
| `multic` | `GetMulticolorOrdering` |
| `indset0` | `GetIndependentSet` |
| `indset1` | `GetIndependentSetByDegree` |
| `indset2` | `GetIndependentSetMinDegree` |
| `indset3` | `GetIndependentSetVertexCover` |
| `indsetr` | `GetIndependentSetRandom` |
| `rndperm` | `GetRandomPermutation` |
| `dblstr` | `PartitionByLevelSets` |
| `rdis` | `PartitionByDissection` |
| `dse` | `PartitionByCenters` |
| `dse2way` | `PartitionByCentersTwoWay` |
| `stripes` | `CutLevelSets` |
| `bfs` | `GetLevelSets` |
| `perphn` | `GetPeripheralNode` |
| `rversp` | `ReversePermutation` |
| `cconex` | `CSRGetConnectedComponents` |
| `blccnx` | `CSRPermuteConnectedComponents` |
| `heapsort` | `HeapSort` |
| `fixheap` | `FixMinHeap` |
| `heapinsert` | `InsertMinHeap` |
| `moveback` | `MoveBackMinHeap` |
| `interchange` | `SwapHeapItems` |
| `fixheapm` | `FixMaxHeap` |
| `heapinsertm` | `InsertMaxHeap` |
| `movebackm` | `MoveBackMaxHeap` |
| `blccn1` | `GetBlockComponents` |
| `anccnx` | `RelabelComponent` |
| `newcnx` | `AppendComponent` |
| `compos` | `ComposePermutation` |
| `invlpw` | `InvertPermutation` |
| `numini` | `SetIdentityPermutation` |
| `ccnicopy` | `CopyIntVector` |
| `tbzero` | `ZeroIntVector` |
| `iplusa` | `ScaleShiftIntVector` |
| `mapper4` | `GrowDomains` |
| `mindom` | `GetSmallestDomain` |
| `find_ctr` | `GetDomainCenter` |
| `get_domns2` | `GetDomainsFromLists` |
| `add_lk` | `AddNodeToDomain` |
| `add_lvst` | `AddLevelSet` |
| `stripes0` | `CutLevels` |
| `maskdeg` | `GetMaskedDegree` |

#### `Sparsekit_IOMethods`

| SPARSKIT name | New name |
| --- | --- |
| `readmt` | `CSCReadHarwellBoeing` |
| `prtmt` | `CSCWriteHarwellBoeing` |
| `readsk` | `CSRReadText` |
| `skit` | `CSRWriteText` |
| `readunf` | `CSRReadBinary` |
| `prtunf` | `CSRWriteBinary` |
| `readsm` | `CSRReadSMMS` |
| `smms` | `WriteSMMS` |
| `dump` | `CSRDisplay` |
| `pspltm` | `PlotPostScript` |
| `pltmt` | `PlotPic` |
| `dinfo1` | `CSCDisplayInfo` |
| `lenstr` | `GetTrimmedLength` |

## Changes in behaviour

Most of these changes fix errors of the original code.

- Reports and messages use `Display`, so their layout differs from SPARSKIT. This
  affects `CSCDisplayInfo`, `VBRDisplayInfo`, `CSRDisplay`, `CSRToVBR`,
  `VBRToCSR`, `CSRWriteText`, `ILUGMRES`, `CSRGetConnectedComponents` and
  `CSRPermuteConnectedComponents`.
- Dummy arguments that hid intrinsics were renamed. The renames are `len` to
  `nlen` (`CSRFilter`, `MSRFilter`, `CSRGetDiagonal`, `BNDToCSR`), `index` to `indx`
  (`AppendComponent`, `CountingSortDescending`), `size` to `domsize` (`PartitionByDissection`) and `size` to `plotsize`
  (`PlotPostScript`). This only affects callers who pass these by keyword.
- `COOToELL`: padding of short rows used the COO row array as if it held CSR
  row pointers, which gave wrong padding. It now counts each row's entries.
- `CSRGetRowMaxAbs`: now returns what it documents, the largest magnitude in each row
  with the sign of the diagonal. Previously it returned `|diagonal| * max`
  and carried the diagonal over from earlier rows when one was missing.
- `PartitionByDissection`: a domain that was split again could restart from a node that had
  already moved to another domain, so nodes were lost or repeated.
- `PartitionByLevelSets`: nodes were lost when a first-level domain was disconnected, because
  the domain size was passed where the size of the graph was needed.
- `PartitionByCenters`, `PartitionByCentersTwoWay`: domains of one node made the helper `GetDomainCenter` use an
  overwritten loop bound and write out of bounds.
- `VBRMatVec`: the result was wrong for rectangular matrices, because it cleared
  as many entries as the matrix has columns instead of rows.
- `CSRAddTranspose`, `CSRAddScaledTranspose`: the result was wrong when the matrix has more rows than
  columns, or when `B` has few nonzeros. They now allocate a small work array.
- `CSRAddDiagonal`: with separate output arrays, the diagonal was not added to the
  existing diagonal elements if another one was missing from `A`.
- `CSRAddSorted`: a row that is empty in both matrices added a false element.
- `CSRAddScaledSorted`: output arrays of exactly the right size were reported as too small.
- `CSRShiftDiagonal`, `CSRAddDiagonal`: `iw` held wrong positions after an insertion.
- `CSRScaleColumns`: `diag` was declared with one value per row instead of per column.
- `CSRToLNK`: rows with exactly one element were lost.
- `SSSToCSR`: the column index of the diagonal elements was not stored.
- `CSRToJAD`: the result was wrong if a row had more than `nrow` elements.
- `SSRToCSRBasic`: the result was wrong if a row had no diagonal element, or if it
  was not the last element of the row.
- `VBRToCSR`, `SSKToSSR`: they wrote past the end of the output arrays before
  they reported that these were too small.
- `SSKToSSR`: with `imod = 2`, the result was wrong if `iao` and `isky` were the
  same array.
- `COOToCSRInPlace`: a matrix without nonzeros gave a wrong `ia` and accesses out of
  bounds.
- `CSRToVBR`: with `job` 1 or 2, old values in `iwk` could change the blocks,
  and an empty first row gave an access out of bounds.
- `SSRToCSR`: with `job` 2 or 3, an empty row could give a wrong `indu` and an
  access out of bounds.
- `CSRToUSS`, `CSRToSSS`: a missing diagonal element left `diag` unset. It is now
  zero.
- `CSRGetElement`: with `sorted = .TRUE.`, it could return an element of the row
  before.
- `CSRGetRowMaxAbs`: the last element of the row before was part of each row.
- `CSRAddBlock`: it could add false elements to the row after the block, and output
  arrays of exactly the right size were reported as too small.
- `CSRGetUpperStart`: an empty row could give a position in the next row.
- `CSRCleanUp`: with `job` 2 or 3, an empty row gave a wrong `indu`.
- `MSRFilter`: the diagonal was not copied to the result.
- `CSRFilter`, `MSRFilter`: `ierr` is now 0 on success. Before, it did not change.
- `CSRGetColumnNorms`, `CSRNormalizeColumns`: the result was wrong if the matrix had more columns than
  rows. `diag` must be as long as the larger of the two sizes.
- `CSRGetBlockColumns`: `iwk(1)` is now zero on return, like the rest of `iwk`.
- `CSRTransposeInPlace`: a matrix without nonzeros gave accesses out of bounds.
- `CSRDivideRows`: `diag` is now `INTENT(INOUT)`, because it is an input if `job`
  is 0.
- `ILUT`, `ILUTP`: each row of `U` now keeps up to `lfil` elements besides the
  diagonal, as documented. Before, it kept `lfil - 1`. The factors can be
  larger, so `iwk` may have to grow.
- `ILUT`, `ILUTP`, `ILUK`: output arrays of exactly the right size were
  reported as too small.
- `ILU0`, `MILU0`: a row without a diagonal element used values that were not
  set. `ierr` is now the number of this row.
- `ILUGMRES`: `im` larger than 50 gave accesses out of bounds. Now `ierr` is -2.
- `ILUGMRES`: a singular matrix could give `NaN` with `ierr = 0`. Now `ierr` is
  -3, and `sol` is the last valid solution.
- `ILUGMRES`: `maxits` is now checked at each iteration, not only at a restart.
- All solvers: if the initial guess or a later iterate was the exact solution,
  most solvers returned `ipar(1) = -3`, often with a wrong `sol`. Now they
  return 0 and the solution.
- `CG`, `BiCG`, `TFQMR`, `BiCGPivot`: with `ipar(3)` -1 or -2, a negative step passed
  the convergence test. They now use the norm of the step.
- `CGNR`, `TFQMR`, `BiCGPivot`: with `ipar(3)` -1, the limit was not computed from
  the first change of the solution.
- All solvers except `FOM`, `GMRES` and `FGMRES`: with `ipar(3)` 999, they
  ignored the limit `ipar(6)`.
- `CG`: with `ipar(3)` 999, the iterates were wrong, because the residual norm
  was not updated.
- `BiCG`: after a breakdown, `sol` did not contain the last updates.
- `BiCGPivot`: after a breakdown, `sol` could contain `NaN`.
- `CSRGetBandwidth`, `CSCGetSkylineSize`: empty rows gave wrong results and accesses out of
  bounds. The indices can now be in any order.
- `CSCGetSkylineSize`: a row that starts after the diagonal made the result too small.
- `CSCGetRowColumnLengths`, `CSCGetDiagonalDominance`: with `sym = .TRUE.`, the rows contained only the stored
  triangle. They are now complete.
- `CSRGetBandPart`: the band held at most `nper` percent of the elements. It now holds
  at least `nper` percent, so `band` can be larger, also in the report of
  `CSCDisplayInfo`. `nper = 100` gave accesses out of bounds.
- `GetImportantDiagonals`: with `ipar1 = 0`, it returned the same empty diagonal several
  times.
- `GetImportantDiagonals`, `CSRGetBandPart`: large matrices gave an integer overflow.
- `VBRDisplayInfo`: `iwk` was declared too small for large blocks. Its size is now
  `nr + nc + 1 + kvstr(nr + 1)`. The report also gave at most 10 block sizes.
- `CSRGetSymmetry`, `CSCGetAverageColumnLength`, `GetImportantDiagonals`: averages and percentages are now in double
  precision.
- `CSRGetSymmetry`, `CSRGetDiagonalDistance`: a matrix without elements gave `NaN`.
- `CSRWriteText`: with `ifmt` below 100, `CSRReadText` could not read a file with negative
  numbers. The columns are now one character wider.
- `CSRWriteText`: a matrix without elements, or a file that is not open for writing,
  stopped the program. It also printed a line to the standard output.
- `CSCWriteHarwellBoeing`: with `job = 1`, the header contained undefined values.
- `CSCWriteHarwellBoeing`, `CSRWriteText`: `ifmt` is now `INTENT(IN)`. Before, a value of 100 or more
  changed, and the next call wrote another format.
- `CSCReadHarwellBoeing`: initial guesses and exact solutions are now read with the format of
  the right-hand sides.
- `CSRReadSMMS`: empty rows at the end left `ia` incomplete, and `nzmax` had to be
  larger than the number of elements. A row index larger than `n` gave an access
  out of bounds. Now `ierr` is 6.
- `WriteSMMS`: indices of 100000 or more gave a file that `CSRReadSMMS` could not read. The
  elements now have 17 digits instead of 14.
- `CSRDisplay`, `PlotPic`: large numbers of rows, columns and elements appeared as stars.
- `PlotPic`: a matrix with one row and one column gave `NaN`.
- `PlotPostScript`: a title with a parenthesis gave a wrong file, and an empty title gave
  an access out of bounds.
- `GetIndependentSetVertexCover`: with `sym = .TRUE.`, it wrote outside of the arrays. With stored
  diagonal elements, `nset` was 0. Without connections, one node was missing.
- `GetIndependentSetRandom`: it wrote the random order to unit 8, which created a file.
- `CSRPermuteConnectedComponents`: it wrote outside of `izs` if `nw` was too small. Now the matrix and
  the blocks also do not change if there is an error.
- `CSRPermuteConnectedComponents`: a block with one element gave a wrong `lpw` and `nbloc`.
- `CSRGetConnectedComponents`, `CSRPermuteConnectedComponents`: a row with one element outside of the diagonal counted as a
  diagonal row, so connected nodes could be in different components.
- `CSRGetConnectedComponents`, `CSRPermuteConnectedComponents`: the largest number of components had to be larger than the
  final number for some matrices.
- `CSRGetConnectedComponents`, `CSRPermuteConnectedComponents`: large numbers in the messages appeared as stars.
- `PartitionByDissection`, `PartitionByCenters`: `ndom = 1` wrote outside of the work arrays, and `PartitionByDissection` gave a
  wrong partition. Now there is one domain with all nodes.
- `PartitionByCenters`: `ndom` larger than `n` gave an error or a wrong partition. Now the last
  domains are empty, as in `PartitionByDissection`.
- `PartitionByLevelSets`, `PartitionByCentersTwoWay`: they changed `nfirst` to 1. Now it is an input only.
- `CutLevels`: it gave no domain if the graph had at most `ip` nodes.
- `CSCDisplayInfo`: the report exchanged the lower and upper bandwidths, and the messages
  about triangular matrices. The diagonal offsets had the wrong sign.
- `CSCDisplayInfo`: with `valued = .FALSE.`, it read `a` and wrote to `ao`. Now they can
  be dummy arrays.
- `CSCDisplayInfo`: the percentages of diagonally dominant rows and columns were
  fractions.
- `CSCDisplayInfo`: for skew-symmetric matrices, the report exchanged the norms of the
  symmetric and the nonsymmetric part.
- `CSCDisplayInfo`: large diagonal offsets appeared as stars or without a space between
  them. They now use a wider line.
- `CSRToBSR` (`jao`) and `BSRToCSR` (`iao`) had array bounds that were too small,
  which failed under `-fcheck=bounds`.

## Known limits and next steps

### Limits

- **Threads:** without the optional `state` argument, each iterative solver keeps
  its state in a shared variable. Pass `state` to run several solves of the
  same solver at once.
- **Singular matrices:** `FOM`, `GMRES`, `FGMRES` and `DQGMRES` can return
  `ipar(1) = 0` with a wrong `sol`. Compute the residual in this case.
- **Array sizes:** the arrays have assumed shape, such as `a(:)`, or an explicit size,
  such as `x(n)`. The routines do not compare the sizes with `n` or `ia`. A build with
  bounds checking finds an assumed-shape array that is too small. To start inside a
  work array, pass a section, such as `w(k:)`, not the element `w(k)`.
- **Kinds:** the routines call BLAS through `F95_BLAS`, which selects the single or
  double precision routine from the type of the arrays. So the calls are right with
  `USE_REAL32` too. `USE_INT64` also needs a compiler option that makes the default
  integer 64-bit, such as `-fdefault-integer-8`, and a BLAS library with 64-bit
  integers. Without the option, the module does not compile.

### Next steps

- Remove code after `RETURN` that never runs. It comes from the old error labels.
  The error codes are set where the errors occur, so results do not change.
- Use `1.0E-4_DFP` instead of `0.0001` in `ILUT` and `ILUD`, as in `ILUTP` and
  `ILUDP`. This changes the value that replaces a zero pivot very slightly.
- Use `REAL(DFP)` in `PlotPostScript` and `PlotPic`. The kind of the argument
  `plotsize` of `PlotPostScript` then changes.
- Decide whether to keep the four private procedures that no routine calls:
  `InsertMaxHeap`, `RelabelComponent`, `AppendComponent` and `CutLevels`.

## License

SPARSKIT is Copyright (C) 2005 the Regents of the University of Minnesota. Its
license is the GNU Lesser General Public License, version 2.1 or any later
version. The text is in [`LICENSE.lgpl2.1`](LICENSE.lgpl2.1).

The files of this module were rewritten in modern Fortran for EASIFEM in
December 2026. They are distributed under the GNU General Public License,
version 3 or any later version, as the rest of base. The documentation of each
procedure names its original author.
