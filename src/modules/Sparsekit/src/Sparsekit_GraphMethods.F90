! This program is a part of EASIFEM library
! Copyright (C) 2020-2026  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https://www.gnu.org/licenses/>
!
! This file is part of the modern Fortran version of SPARSKIT 2, which was
! written by Yousef Saad and others.
! Copyright (C) 2005 the Regents of the University of Minnesota
! SPARSKIT is licensed under the GNU Lesser General Public License,
! version 2.1 or any later version (src/modules/Sparsekit/LICENSE.lgpl2.1).
! Changed in December 2026: rewritten in modern Fortran for EASIFEM.

!> author: Y. Saad
! date: 2026-12-20
! summary: Colorings, partitions and components of the graph of a matrix
!
! The code is in these submodules:
!
! - `Sparsekit_GraphMethods@ColoringMethods.F90`
! - `Sparsekit_GraphMethods@PartitionMethods.F90`
! - `Sparsekit_GraphMethods@ConnectedComponentMethods.F90`
!
! Changes:
!
!   - 2026-12-20: Moved from the module `Sparsekit`

MODULE Sparsekit_GraphMethods
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: CSRPermuteConnectedComponents
PUBLIC :: CSRGetConnectedComponents
PUBLIC :: GetMulticolorOrdering
PUBLIC :: GetIndependentSet
PUBLIC :: GetIndependentSetByDegree
PUBLIC :: GetIndependentSetMinDegree
PUBLIC :: GetIndependentSetVertexCover
PUBLIC :: GetIndependentSetRandom
PUBLIC :: GetRandomPermutation
PUBLIC :: PartitionByLevelSets
PUBLIC :: PartitionByDissection
PUBLIC :: PartitionByCentersTwoWay
PUBLIC :: PartitionByCenters
PUBLIC :: GetLevelSets
PUBLIC :: GetCuthillMcKeeOrdering
PUBLIC :: CutLevelSets
PUBLIC :: GetPeripheralNode
PUBLIC :: ReversePermutation

! private helpers
PRIVATE :: HeapSort
PRIVATE :: FixMinHeap
PRIVATE :: InsertMinHeap
PRIVATE :: SwapHeapItems
PRIVATE :: MoveBackMinHeap
PRIVATE :: FixMaxHeap
PRIVATE :: InsertMaxHeap
PRIVATE :: MoveBackMaxHeap
PRIVATE :: RelabelComponent
PRIVATE :: AppendComponent
PRIVATE :: GetBlockComponents
PRIVATE :: CopyIntVector
PRIVATE :: ComposePermutation
PRIVATE :: InvertPermutation
PRIVATE :: SetIdentityPermutation
PRIVATE :: ZeroIntVector
PRIVATE :: ScaleShiftIntVector
PRIVATE :: AddLevelSet
PRIVATE :: AddNodeToDomain
PRIVATE :: GetDomainCenter
PRIVATE :: GetDomainsFromLists
PRIVATE :: GetSmallestDomain
PRIVATE :: GrowDomains
PRIVATE :: GetMaskedDegree
PRIVATE :: CutLevels

!----------------------------------------------------------------------------
!                                          GetMulticolorOrdering@GraphMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-20
! summary: Find a multicolor ordering
!
! Gives a color to each node of the graph of a square matrix. Two nodes with
! an element in common have different colors. The method is a greedy
! algorithm, so the number of colors is not always the smallest one. It is at
! most the largest degree plus one.
!
! The pattern of the matrix must be symmetric. Otherwise, neighbours can have
! the same color. The matrix can be in CSR, CSC or MSR format.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `multic`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/GetMulticolorOrdering_test_1.F90)
!
! See also: [[GetIndependentSet]], [[GetIndependentSetMinDegree]],
! [[GetRandomPermutation]]

INTERFACE
  MODULE SUBROUTINE GetMulticolorOrdering(n, ja, ia, ncol, kolrs, il, iord, &
    maxcol, ierr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column indices of the elements
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of colors
    INTEGER(I4B), INTENT(OUT) :: kolrs(n)
    !! color of each node
    INTEGER(I4B), INTENT(IN) :: maxcol
    !! largest number of colors
    INTEGER(I4B), INTENT(OUT) :: il(maxcol + 1)
    !! The rows `il(k)` to `il(k + 1) - 1` of the permuted matrix have the
    !! color `k`.
    INTEGER(I4B), INTENT(INOUT) :: iord(n)
    !! On entry, it is the order in which the routine visits the nodes.
    !! Use `1, 2, ..., n` if there is no preference.
    !! On return, row `i` becomes row `iord(i)`.
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! 1 if the matrix needs more than `maxcol` colors.
  END SUBROUTINE GetMulticolorOrdering
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetIndependentSet@GraphMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-20
! summary: Find an independent set with a greedy algorithm
!
! Finds an independent set of nodes in the graph of a square matrix. No two
! nodes of the set have an element in common. The permutation puts these nodes
! first, so the leading block of the permuted matrix is diagonal. Each other
! node has a neighbour in the set.
!
! The routine visits the nodes in their natural order. The matrix can be
! in CSR, CSC or MSR format.
!
! If the pattern is not symmetric, `ja` and `ia` must also contain the
! transposed matrix. Its row pointers are then in `ia(iptr)` to
! `ia(iptr + n)`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `indset0`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/GetIndependentSet_test_1.F90)
!
! See also: [[GetIndependentSetByDegree]], [[GetIndependentSetMinDegree]],
! [[GetIndependentSetVertexCover]], [[GetIndependentSetRandom]]

INTERFACE
  MODULE SUBROUTINE GetIndependentSet(n, ja, ia, nset, iord, riord, sym, iptr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column indices of the elements
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(OUT) :: nset
    !! number of nodes in the independent set
    INTEGER(I4B), INTENT(OUT) :: iord(:)
    !! permutation. Row `i` becomes row `iord(i)`.
    INTEGER(I4B), INTENT(INOUT) :: riord(:)
    !! inverse permutation.
    !! The first `nset` values are the nodes of the set.
    LOGICAL(LGT), INTENT(IN) :: sym
    !! `.TRUE.` if the pattern of the matrix is symmetric
    INTEGER(I4B), INTENT(IN) :: iptr
    !! position in `ia` of the pointers of the transposed matrix.
    !! The routine only uses it if `sym` is `.FALSE.`
  END SUBROUTINE GetIndependentSet
END INTERFACE

!----------------------------------------------------------------------------
!                                      GetIndependentSetByDegree@GraphMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-20
! summary: Find an independent set, small degrees first
!
! Finds an independent set of nodes in the graph of a square matrix. No two
! nodes of the set have an element in common. The permutation puts these nodes
! first, so the leading block of the permuted matrix is diagonal. Each other
! node has a neighbour in the set.
!
! The routine visits the nodes in the order of increasing degree. This often
! gives a larger set than [[GetIndependentSet]]. The matrix can be in CSR, CSC
! or MSR format.
!
! If the pattern is not symmetric, `ja` and `ia` must also contain the
! transposed matrix. Its row pointers are then in `ia(iptr)` to
! `ia(iptr + n)`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `indset1`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/GetIndependentSetByDegree_test_1.F90)
!
! See also: [[GetIndependentSet]], [[GetIndependentSetMinDegree]],
! [[GetIndependentSetVertexCover]], [[GetIndependentSetRandom]]

INTERFACE
  MODULE SUBROUTINE GetIndependentSetByDegree(n, ja, ia, nset, iord, riord, &
    iw, sym, iptr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column indices of the elements
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(OUT) :: nset
    !! number of nodes in the independent set
    INTEGER(I4B), INTENT(OUT) :: iord(:)
    !! permutation. Row `i` becomes row `iord(i)`.
    INTEGER(I4B), INTENT(OUT) :: riord(:)
    !! inverse permutation.
    !! The first `nset` values are the nodes of the set.
    INTEGER(I4B), INTENT(OUT) :: iw(:)
    !! integer work array with `n` elements
    LOGICAL(LGT), INTENT(IN) :: sym
    !! `.TRUE.` if the pattern of the matrix is symmetric
    INTEGER(I4B), INTENT(IN) :: iptr
    !! position in `ia` of the pointers of the transposed matrix.
    !! The routine only uses it if `sym` is `.FALSE.`
  END SUBROUTINE GetIndependentSetByDegree
END INTERFACE

!----------------------------------------------------------------------------
!                                     GetIndependentSetMinDegree@GraphMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-20
! summary: Find an independent set with local minimization
!
! Finds an independent set of nodes in the graph of a square matrix. No two
! nodes of the set have an element in common. The permutation puts these nodes
! first, so the leading block of the permuted matrix is diagonal. Each other
! node has a neighbour in the set.
!
! The routine always takes a node with the smallest degree in the remaining
! graph. It uses a heap to find this node. The matrix can be in CSR, CSC or
! MSR format.
!
! If the pattern is not symmetric, `ja` and `ia` must also contain the
! transposed matrix. Its row pointers are then in `ia(iptr)` to
! `ia(iptr + n)`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `indset2`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/GetIndependentSetMinDegree_test_1.F90)
!
! See also: [[GetIndependentSet]], [[GetIndependentSetByDegree]],
! [[GetIndependentSetVertexCover]], [[GetIndependentSetRandom]]

INTERFACE
  MODULE SUBROUTINE GetIndependentSetMinDegree(n, ja, ia, nset, iord, riord, &
    iw, sym, iptr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column indices of the elements
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(OUT) :: nset
    !! number of nodes in the independent set
    INTEGER(I4B), INTENT(OUT) :: iord(n)
    !! permutation. Row `i` becomes row `iord(i)`.
    INTEGER(I4B), INTENT(OUT) :: riord(n)
    !! inverse permutation.
    !! The first `nset` values are the nodes of the set.
    INTEGER(I4B), INTENT(OUT) :: iw(n)
    !! integer work array with `n` elements
    LOGICAL(LGT), INTENT(IN) :: sym
    !! `.TRUE.` if the pattern of the matrix is symmetric
    INTEGER(I4B), INTENT(IN) :: iptr
    !! position in `ia` of the pointers of the transposed matrix.
    !! The routine only uses it if `sym` is `.FALSE.`
  END SUBROUTINE GetIndependentSetMinDegree
END INTERFACE

!----------------------------------------------------------------------------
!                                   GetIndependentSetVertexCover@GraphMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-20
! summary: Find an independent set from a vertex cover
!
! Finds an independent set of nodes in the graph of a square matrix. No two
! nodes of the set have an element in common. The permutation puts these nodes
! first, so the leading block of the permuted matrix is diagonal.
!
! The routine removes a node with the largest degree, until the remaining
! nodes have no connections. It uses a heap to find this node. A removed node
! does not always have a neighbour in the set. The matrix can be in CSR,
! CSC or MSR format.
!
! If the pattern is not symmetric, `ja` and `ia` must also contain the
! transposed matrix. Its row pointers are then in `ia(iptr)` to
! `ia(iptr + n)`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Stop in time if `sym` is `.TRUE.`
!   - 2026-12-20: Ignore the diagonal elements
!   - 2026-12-20: Accept a matrix without connections
!   - 2026-12-20: Renamed from `indset3`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/GetIndependentSetVertexCover_test_1.F90)
!
! See also: [[GetIndependentSet]], [[GetIndependentSetByDegree]],
! [[GetIndependentSetMinDegree]], [[GetIndependentSetRandom]]

INTERFACE
  MODULE SUBROUTINE GetIndependentSetVertexCover(n, ja, ia, nset, iord, &
    riord, iw, sym, iptr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column indices of the elements
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(OUT) :: nset
    !! number of nodes in the independent set
    INTEGER(I4B), INTENT(OUT) :: iord(n)
    !! permutation. Row `i` becomes row `iord(i)`.
    INTEGER(I4B), INTENT(OUT) :: riord(n)
    !! inverse permutation.
    !! The first `nset` values are the nodes of the set.
    INTEGER(I4B), INTENT(OUT) :: iw(n)
    !! integer work array with `n` elements
    LOGICAL(LGT), INTENT(IN) :: sym
    !! `.TRUE.` if the pattern of the matrix is symmetric
    INTEGER(I4B), INTENT(IN) :: iptr
    !! position in `ia` of the pointers of the transposed matrix.
    !! The routine only uses it if `sym` is `.FALSE.`
  END SUBROUTINE GetIndependentSetVertexCover
END INTERFACE

!----------------------------------------------------------------------------
!                                        GetIndependentSetRandom@GraphMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-20
! summary: Find an independent set in a random order
!
! Finds an independent set of nodes in the graph of a square matrix. No two
! nodes of the set have an element in common. The permutation puts these nodes
! first, so the leading block of the permuted matrix is diagonal. Each other
! node has a neighbour in the set.
!
! The routine visits the nodes in a random order, from
! [[GetRandomPermutation]]. Two calls can give different sets. The matrix can
! be in CSR, CSC or MSR format.
!
! If the pattern is not symmetric, `ja` and `ia` must also contain the
! transposed matrix. Its row pointers are then in `ia(iptr)` to
! `ia(iptr + n)`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Do not write the random order to unit 8
!   - 2026-12-20: Renamed from `indsetr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/GetIndependentSetRandom_test_1.F90)
!
! See also: [[GetIndependentSet]], [[GetIndependentSetByDegree]],
! [[GetIndependentSetMinDegree]], [[GetRandomPermutation]]

INTERFACE
  MODULE SUBROUTINE GetIndependentSetRandom(n, ja, ia, nset, iord, riord, &
    sym, iptr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column indices of the elements
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(OUT) :: nset
    !! number of nodes in the independent set
    INTEGER(I4B), INTENT(OUT) :: iord(:)
    !! permutation. Row `i` becomes row `iord(i)`.
    INTEGER(I4B), INTENT(INOUT) :: riord(:)
    !! inverse permutation.
    !! The first `nset` values are the nodes of the set.
    LOGICAL(LGT), INTENT(IN) :: sym
    !! `.TRUE.` if the pattern of the matrix is symmetric
    INTEGER(I4B), INTENT(IN) :: iptr
    !! position in `ia` of the pointers of the transposed matrix.
    !! The routine only uses it if `sym` is `.FALSE.`
  END SUBROUTINE GetIndependentSetRandom
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetRandomPermutation@GraphMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-20
! summary: Generate a random permutation
!
! Generates a random permutation of the numbers from 1 to `n`. The routine
! uses the intrinsic `RANDOM_NUMBER`. Call the intrinsic `RANDOM_SEED` first
! to get the same permutation again.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `rndperm`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/GetRandomPermutation_test_1.F90)
!
! See also: [[GetIndependentSetRandom]], [[GetMulticolorOrdering]]

INTERFACE
  MODULE SUBROUTINE GetRandomPermutation(n, iord, iseed)
    INTEGER(I4B), INTENT(IN) :: n
    !! size of the permutation
    INTEGER(I4B), INTENT(OUT) :: iord(n)
    !! permutation
    INTEGER(I4B), INTENT(IN) :: iseed
    !! a number that changes the result.
    !! It does not set the state of the random generator.
  END SUBROUTINE GetRandomPermutation
END INTERFACE

INTERFACE
  MODULE SUBROUTINE HeapSort(a, ind, rind, n, ncut)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: n
    INTEGER(I4B), INTENT(IN) :: ncut
    INTEGER(I4B), INTENT(INOUT) :: a(:)
    INTEGER(I4B), INTENT(INOUT) :: ind(n)
    INTEGER(I4B), INTENT(INOUT) :: rind(n)
  END SUBROUTINE HeapSort
  MODULE SUBROUTINE FixMinHeap(a, ind, rind, jkey, vacant, last)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: jkey
    INTEGER(I4B), INTENT(INOUT) :: vacant
    INTEGER(I4B), INTENT(IN) :: last
    INTEGER(I4B), INTENT(INOUT) :: a(:)
    INTEGER(I4B), INTENT(INOUT) :: ind(:)
    INTEGER(I4B), INTENT(INOUT) :: rind(:)
  END SUBROUTINE FixMinHeap
  MODULE SUBROUTINE InsertMinHeap(a, ind, rind, jkey, child, node)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: jkey
    INTEGER(I4B), INTENT(INOUT) :: child
    INTEGER(I4B), INTENT(IN) :: node
    INTEGER(I4B), INTENT(INOUT) :: a(:)
    INTEGER(I4B), INTENT(INOUT) :: ind(:)
    INTEGER(I4B), INTENT(INOUT) :: rind(:)
  END SUBROUTINE InsertMinHeap
  MODULE SUBROUTINE SwapHeapItems(a, ind, rind, i, j)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: i
    INTEGER(I4B), INTENT(IN) :: j
    INTEGER(I4B), INTENT(INOUT) :: a(:)
    INTEGER(I4B), INTENT(INOUT) :: ind(:)
    INTEGER(I4B), INTENT(INOUT) :: rind(:)
  END SUBROUTINE SwapHeapItems
  MODULE SUBROUTINE MoveBackMinHeap(a, ind, rind, last)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: last
    INTEGER(I4B), INTENT(INOUT) :: a(:)
    INTEGER(I4B), INTENT(INOUT) :: ind(:)
    INTEGER(I4B), INTENT(INOUT) :: rind(:)
  END SUBROUTINE MoveBackMinHeap
  MODULE SUBROUTINE FixMaxHeap(a, ind, rind, jkey, vacant, last)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: jkey
    INTEGER(I4B), INTENT(INOUT) :: vacant
    INTEGER(I4B), INTENT(IN) :: last
    INTEGER(I4B), INTENT(INOUT) :: a(:)
    INTEGER(I4B), INTENT(INOUT) :: ind(:)
    INTEGER(I4B), INTENT(INOUT) :: rind(:)
  END SUBROUTINE FixMaxHeap
  MODULE SUBROUTINE InsertMaxHeap(a, ind, rind, jkey, child, node)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: jkey
    INTEGER(I4B), INTENT(INOUT) :: child
    INTEGER(I4B), INTENT(IN) :: node
    INTEGER(I4B), INTENT(INOUT) :: a(:)
    INTEGER(I4B), INTENT(INOUT) :: ind(:)
    INTEGER(I4B), INTENT(INOUT) :: rind(:)
  END SUBROUTINE InsertMaxHeap
  MODULE SUBROUTINE MoveBackMaxHeap(a, ind, rind, last)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: last
    INTEGER(I4B), INTENT(INOUT) :: a(:)
    INTEGER(I4B), INTENT(INOUT) :: ind(:)
    INTEGER(I4B), INTENT(INOUT) :: rind(:)
  END SUBROUTINE MoveBackMaxHeap
END INTERFACE

!----------------------------------------------------------------------------
!                                           PartitionByLevelSets@GraphMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-20
! summary: Partition a graph in two directions with level sets
!
! Divides the nodes of a graph into domains of almost the same size. First,
! the routine finds the level sets of the graph, and cuts them into `ip1`
! large domains. Then it cuts each large domain into `ip2` small domains in
! the same way.
!
! The pattern of the matrix must be symmetric.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: `nfirst` does not change
!   - 2026-12-20: Renamed from `dblstr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/PartitionByLevelSets_test_1.F90)
!
! See also: [[PartitionByDissection]], [[PartitionByCentersTwoWay]],
! [[CutLevelSets]], [[GetLevelSets]]

INTERFACE
  MODULE SUBROUTINE PartitionByLevelSets(n, ja, ia, ip1, ip2, nfirst, riord, &
    ndom, map, mapptr, mask, levels, iwk)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of nodes in the graph. It is the number of rows of the matrix.
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column indices of the elements
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(IN) :: ip1
    !! number of large domains
    INTEGER(I4B), INTENT(IN) :: ip2
    !! number of small domains in each large domain
    INTEGER(I4B), INTENT(IN) :: nfirst
    !! number of nodes in the first level, at least 1
    INTEGER(I4B), INTENT(INOUT) :: riord(:)
    !! On entry, the first `nfirst` values are the nodes of the first level.
    !! The routine uses all `n` elements as a work array.
    INTEGER(I4B), INTENT(INOUT) :: ndom
    !! number of domains. It is `ip1*ip2`, or less if a large domain has fewer
    !! than `ip2` nodes.
    INTEGER(I4B), INTENT(INOUT) :: map(:)
    !! nodes of the first domain, then of the second, and so on
    INTEGER(I4B), INTENT(INOUT) :: mapptr(:)
    !! position in `map` of the first node of each domain.
    !! It has one element more than the number of domains.
    INTEGER(I4B), INTENT(OUT) :: mask(:)
    !! On return, it is the large domain of each node if `ip2` is not 1.
    !! Otherwise, it is 1 for all nodes.
    INTEGER(I4B), INTENT(INOUT) :: levels(:)
    !! integer work array with `n + 1` elements
    INTEGER(I4B), INTENT(INOUT) :: iwk(:)
    !! integer work array with `n + ip1 + 1` elements
  END SUBROUTINE PartitionByLevelSets
END INTERFACE

!----------------------------------------------------------------------------
!                                          PartitionByDissection@GraphMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-20
! summary: Partition a graph by recursive dissection
!
! Divides the nodes of a graph into `ndom` domains. The routine cuts the graph
! into two parts. Then it cuts the largest domain into two parts, until there
! are `ndom` domains. The level sets of a domain show where to cut it.
!
! The pattern of the matrix must be symmetric.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Accept `ndom = 1`
!   - 2026-12-20: Renamed from `rdis`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/PartitionByDissection_test_1.F90)
!
! See also: [[PartitionByLevelSets]], [[PartitionByCenters]],
! [[GetPeripheralNode]]

INTERFACE
  MODULE SUBROUTINE PartitionByDissection(n, ja, ia, ndom, map, mapptr, &
    mask, levels, domsize, iptr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of nodes in the graph. It is the number of rows of the matrix.
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column indices of the elements
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(IN) :: ndom
    !! number of domains, at least 1.
    !! If it is larger than `n`, the last domains are empty.
    INTEGER(I4B), INTENT(INOUT) :: map(:)
    !! nodes of the first domain, then of the second, and so on
    INTEGER(I4B), INTENT(INOUT) :: mapptr(:)
    !! position in `map` of the first node of each domain.
    !! It has one element more than the number of domains.
    INTEGER(I4B), INTENT(OUT) :: mask(:)
    !! domain of each node
    INTEGER(I4B), INTENT(INOUT) :: levels(:)
    !! integer work array with `n + 1` elements
    INTEGER(I4B), INTENT(INOUT) :: domsize(ndom)
    !! integer work array
    INTEGER(I4B), INTENT(INOUT) :: iptr(ndom)
    !! integer work array
  END SUBROUTINE PartitionByDissection
END INTERFACE

!----------------------------------------------------------------------------
!                                       PartitionByCentersTwoWay@GraphMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-20
! summary: Improve the partition of `PartitionByLevelSets`
!
! Divides the nodes of a graph into domains. The first partition comes from
! `PartitionByLevelSets`. For each domain, the routine finds a node near its
! center. Then all domains grow from their centers, one level at a time, and
! the smallest domain grows first. The routine does this three times.
!
! The pattern of the matrix must be symmetric.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: `nfirst` does not change
!   - 2026-12-20: Renamed from `dse2way`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/PartitionByCentersTwoWay_test_1.F90)
!
! See also: [[PartitionByCenters]], [[PartitionByLevelSets]]

INTERFACE
  MODULE SUBROUTINE PartitionByCentersTwoWay(n, ja, ia, ip1, ip2, nfirst, &
    riord, ndom, dom, idom, mask, jwk, link)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of nodes in the graph. It is the number of rows of the matrix.
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column indices of the elements
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(IN) :: ip1
    !! number of large domains, for `PartitionByLevelSets`
    INTEGER(I4B), INTENT(IN) :: ip2
    !! number of small domains in each large domain, for
    !! `PartitionByLevelSets`
    INTEGER(I4B), INTENT(IN) :: nfirst
    !! number of nodes in the first level, at least 1
    INTEGER(I4B), INTENT(INOUT) :: riord(:)
    !! On entry, the first `nfirst` values are the nodes of the first level.
    !! The routine uses all `n` elements as a work array.
    INTEGER(I4B), INTENT(INOUT) :: ndom
    !! number of domains. It is `ip1*ip2`, or less if a large domain has fewer
    !! than `ip2` nodes.
    INTEGER(I4B), INTENT(INOUT) :: dom(:)
    !! nodes of the first domain, then of the second, and so on
    INTEGER(I4B), INTENT(INOUT) :: idom(:)
    !! position in `dom` of the first node of each domain.
    !! It has one element more than the number of domains.
    INTEGER(I4B), INTENT(INOUT) :: mask(:)
    !! domain of each node
    INTEGER(I4B), INTENT(INOUT) :: jwk(:)
    !! integer work array with `3*n + 1` elements
    INTEGER(I4B), INTENT(INOUT) :: link(:)
    !! integer work array with `n + 1` elements
  END SUBROUTINE PartitionByCentersTwoWay
END INTERFACE

!----------------------------------------------------------------------------
!                                             PartitionByCenters@GraphMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-20
! summary: Improve the partition of `PartitionByDissection`
!
! Divides the nodes of a graph into `ndom` domains. The first partition comes
! from `PartitionByDissection`. For each domain, the routine finds a node near
! its center. Then all domains grow from their centers, one level at a time,
! and the smallest domain grows first. The routine does this three times.
!
! The pattern of the matrix must be symmetric.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Accept `ndom = 1`, and `ndom` larger than `n`
!   - 2026-12-20: Renamed from `dse`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/PartitionByCenters_test_1.F90)
!
! See also: [[PartitionByCentersTwoWay]], [[PartitionByDissection]]

INTERFACE
  MODULE SUBROUTINE PartitionByCenters(n, ja, ia, ndom, riord, dom, idom, &
    mask, jwk, link)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of nodes in the graph. It is the number of rows of the matrix.
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column indices of the elements
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(IN) :: ndom
    !! number of domains, at least 1.
    !! If it is larger than `n`, the last domains are empty.
    INTEGER(I4B), INTENT(OUT) :: riord(:)
    !! integer work array with `n` elements
    INTEGER(I4B), INTENT(INOUT) :: dom(:)
    !! nodes of the first domain, then of the second, and so on
    INTEGER(I4B), INTENT(INOUT) :: idom(:)
    !! position in `dom` of the first node of each domain.
    !! It has one element more than the number of domains.
    INTEGER(I4B), INTENT(INOUT) :: mask(:)
    !! domain of each node
    INTEGER(I4B), INTENT(INOUT) :: jwk(:)
    !! integer work array with `3*n + 1` elements
    INTEGER(I4B), INTENT(INOUT) :: link(:)
    !! integer work array with `n + 1` elements
  END SUBROUTINE PartitionByCenters
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetLevelSets@GraphMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-20
! summary: Find the level sets of a graph
!
! Visits the nodes of a graph level by level. The first level comes from the
! caller. The next level has all new neighbours of the nodes in the previous
! level. This is a breadth-first search. The order of the nodes is the
! Cuthill-McKee order without sorting by degree.
!
! If some nodes are not connected to the first level, the routine starts again
! from one of them. This node forms a new level.
!
! The routine only visits nodes with `mask(i)` equal to `maskval`. The nodes
! of the first level do not need this value.
!
! If the pattern of the matrix is not symmetric, the routine only follows the
! elements of each row.
!
! @warning
! On return, `mask` is `maskval` for all nodes of the first level, also if it
! was different on entry.
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `bfs`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/GetLevelSets_test_1.F90)
!
! See also: [[GetPeripheralNode]], [[CutLevelSets]], [[ReversePermutation]],
! [[PartitionByLevelSets]]

INTERFACE
  MODULE SUBROUTINE GetLevelSets(n, ja, ia, nfirst, iperm, mask, maskval, &
    riord, levels, nlev)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of nodes in the graph. It is the number of rows of the matrix.
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column indices of the elements
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(IN) :: nfirst
    !! number of nodes in the first level, at least 1
    INTEGER(I4B), INTENT(IN) :: iperm(n)
    !! order of the nodes in which the routine looks for a new start.
    !! If `iperm(1)` is 0, the order is `1, 2, ..., n`.
    INTEGER(I4B), INTENT(INOUT) :: mask(n)
    !! marks the nodes to visit. The routine changes it, and restores it at
    !! the end.
    INTEGER(I4B), INTENT(IN) :: maskval
    !! value of `mask` for the nodes to visit. It must be larger than 0.
    INTEGER(I4B), INTENT(INOUT) :: riord(:)
    !! On entry, the first `nfirst` values are the nodes of the first level.
    !! On return, it has all visited nodes, level by level.
    INTEGER(I4B), INTENT(INOUT) :: levels(:)
    !! position in `riord` of the first node of each level.
    !! It has `nlev + 1` elements, so at most `n + 1`.
    INTEGER(I4B), INTENT(OUT) :: nlev
    !! number of levels
  END SUBROUTINE GetLevelSets
END INTERFACE

!----------------------------------------------------------------------------
!                                       GetCuthillMcKeeOrdering@GraphMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Find the Cuthill-McKee ordering of a graph
!
! Orders the nodes so that neighbours have close numbers. The permuted matrix
! then has a small bandwidth. Call [[ReversePermutation]] on `riord` to get
! the reverse Cuthill-McKee (RCM) ordering. It has the same bandwidth, and
! often less fill-in in a factorization.
!
! 1. Find a pseudo-peripheral node, as [[GetPeripheralNode]] does. It is the
!    first node.
! 2. Visit the nodes in their new order. Add the new neighbours of each node,
!    by increasing degree. For equal degrees, the smaller node is first.
! 3. If the graph has more connected components, do the same for each one.
!
! [[GetLevelSets]] gives a similar order, but it does not sort by degree.
!
! The pattern of the matrix should be symmetric. Otherwise, `riord` is still a
! permutation, but the bandwidth can be large. The diagonal has no effect.
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/GetCuthillMcKeeOrdering_test_1.F90)
!
! See also: [[GetLevelSets]], [[GetPeripheralNode]], [[ReversePermutation]],
! [[CSRPermute]]

INTERFACE
  MODULE SUBROUTINE GetCuthillMcKeeOrdering(n, ja, ia, riord, mask, degree)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of nodes in the graph. It is the number of rows of the matrix.
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column indices of the elements
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(INOUT) :: riord(:)
    !! nodes in the new order. Row `i` of the permuted matrix is row
    !! `riord(i)` of the matrix. It has at least `n` elements.
    INTEGER(I4B), INTENT(INOUT) :: mask(:)
    !! integer work array with `n` elements
    INTEGER(I4B), INTENT(INOUT) :: degree(:)
    !! On return, it is the number of neighbours of each node.
    !! It has at least `n` elements.
  END SUBROUTINE GetCuthillMcKeeOrdering
END INTERFACE

!----------------------------------------------------------------------------
!                                                   CutLevelSets@GraphMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-20
! summary: Cut the level sets of a graph into domains
!
! Divides the nodes of a graph into `ip` domains of almost the same size. The
! routine takes the nodes in the order of `GetLevelSets`, so a domain is a
! stripe of successive levels. A cut can be inside a level.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `stripes`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CutLevelSets_test_1.F90)
!
! See also: [[GetLevelSets]], [[GetPeripheralNode]], [[PartitionByLevelSets]]

INTERFACE
  MODULE SUBROUTINE CutLevelSets(nlev, riord, levels, ip, map, mapptr, ndom)
    INTEGER(I4B), INTENT(IN) :: nlev
    !! number of levels, from `GetLevelSets`
    INTEGER(I4B), INTENT(IN) :: riord(:)
    !! nodes, level by level, from `GetLevelSets`
    INTEGER(I4B), INTENT(IN) :: levels(nlev + 1)
    !! position in `riord` of the first node of each level, from
    !! `GetLevelSets`.
    !! `levels(1)` must be 1.
    INTEGER(I4B), INTENT(IN) :: ip
    !! wanted number of domains
    INTEGER(I4B), INTENT(INOUT) :: map(:)
    !! nodes of the first domain, then of the second, and so on
    INTEGER(I4B), INTENT(INOUT) :: mapptr(:)
    !! position in `map` of the first node of each domain.
    !! It has one element more than the number of domains.
    INTEGER(I4B), INTENT(OUT) :: ndom
    !! number of domains. It is `ip`, or the number of nodes if that is
    !! smaller.
  END SUBROUTINE CutLevelSets
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetPeripheralNode@GraphMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-20
! summary: Find a node at the border of a graph
!
! Finds a pseudo-peripheral node, and the level sets from this node. Such a
! node is almost as far as possible from some other node, so there are many
! levels.
!
! The routine finds the level sets from `init`. Then it takes the node of the
! last level with the fewest neighbours, and starts again from there. It stops
! when the number of levels does not increase.
!
! The routine only visits nodes with `mask(i)` equal to `maskval`. The pattern
! of the matrix must be symmetric.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `perphn`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/GetPeripheralNode_test_1.F90)
!
! See also: [[GetLevelSets]], [[CutLevelSets]], [[PartitionByDissection]]

INTERFACE
  MODULE SUBROUTINE GetPeripheralNode(n, ja, ia, init, mask, maskval, nlev, &
    riord, levels)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of nodes in the graph. It is the number of rows of the matrix.
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column indices of the elements
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(INOUT) :: init
    !! On entry, it is the first node to try. Its `mask` must be `maskval`.
    !! On return, it is the node that the routine found.
    INTEGER(I4B), INTENT(INOUT) :: mask(:)
    !! marks the nodes to visit. The routine changes it, and restores it at
    !! the end.
    INTEGER(I4B), INTENT(IN) :: maskval
    !! value of `mask` for the nodes to visit. It must be larger than 0.
    INTEGER(I4B), INTENT(INOUT) :: nlev
    !! number of levels
    INTEGER(I4B), INTENT(INOUT) :: riord(:)
    !! visited nodes, level by level
    INTEGER(I4B), INTENT(INOUT) :: levels(:)
    !! position in `riord` of the first node of each level.
    !! It has `nlev + 1` elements, so at most `n + 1`.
  END SUBROUTINE GetPeripheralNode
END INTERFACE

!----------------------------------------------------------------------------
!                                             ReversePermutation@GraphMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-20
! summary: Reverse a permutation
!
! Reverses the order of the values in an array. For example, this changes a
! Cuthill-McKee order from `GetLevelSets` into a reverse Cuthill-McKee order.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `rversp`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/ReversePermutation_test_1.F90)
!
! See also: [[GetLevelSets]], [[CSRPermute]]

INTERFACE
  MODULE SUBROUTINE ReversePermutation(n, riord)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of values
    INTEGER(I4B), INTENT(INOUT) :: riord(n)
    !! array to reverse
  END SUBROUTINE ReversePermutation
END INTERFACE

INTERFACE
  MODULE SUBROUTINE AddLevelSet(istart, iend, riord, ja, ia, mask, maskval)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(INOUT) :: iend
    INTEGER(I4B), INTENT(INOUT) :: istart
    INTEGER(I4B), INTENT(IN) :: maskval
    INTEGER(I4B), INTENT(INOUT) :: riord(:)
    INTEGER(I4B), INTENT(IN) :: ja(:)
    INTEGER(I4B), INTENT(IN) :: ia(:)
    INTEGER(I4B), INTENT(INOUT) :: mask(:)
  END SUBROUTINE AddLevelSet
  MODULE SUBROUTINE CutLevels(ip, nlev, il, ndom, iptr)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: ip
    INTEGER(I4B), INTENT(IN) :: nlev
    INTEGER(I4B), INTENT(OUT) :: ndom
    INTEGER(I4B), INTENT(IN) :: il(:)
    INTEGER(I4B), INTENT(INOUT) :: iptr(:)
  END SUBROUTINE CutLevels
  MODULE INTEGER(I4B) FUNCTION GetMaskedDegree(ja, ia, nod, mask, maskval)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: nod
    INTEGER(I4B), INTENT(IN) :: maskval
    INTEGER(I4B), INTENT(IN) :: ja(:)
    INTEGER(I4B), INTENT(IN) :: ia(:)
    INTEGER(I4B), INTENT(IN) :: mask(:)
  END FUNCTION GetMaskedDegree
  MODULE SUBROUTINE GrowDomains(n, ja, ia, ndom, nodes, levst, marker, link)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: n
    INTEGER(I4B), INTENT(IN) :: ndom
    INTEGER(I4B), INTENT(IN) :: ja(:)
    INTEGER(I4B), INTENT(IN) :: ia(:)
    INTEGER(I4B), INTENT(INOUT) :: marker(n)
    INTEGER(I4B), INTENT(INOUT) :: levst(2*ndom)
    INTEGER(I4B), INTENT(INOUT) :: nodes(:)
    INTEGER(I4B), INTENT(INOUT) :: link(:)
  END SUBROUTINE GrowDomains
  MODULE SUBROUTINE GetDomainsFromLists(ndom, nodes, link, levst, riord, iptr)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: ndom
    INTEGER(I4B), INTENT(IN) :: nodes(:)
    INTEGER(I4B), INTENT(IN) :: link(:)
    INTEGER(I4B), INTENT(IN) :: levst(:)
    INTEGER(I4B), INTENT(INOUT) :: riord(:)
    INTEGER(I4B), INTENT(INOUT) :: iptr(:)
  END SUBROUTINE GetDomainsFromLists
  MODULE FUNCTION GetSmallestDomain(n, ndom, link)
    IMPLICIT NONE
    INTEGER(I4B) :: GetSmallestDomain
    INTEGER(I4B), INTENT(IN) :: n
    INTEGER(I4B), INTENT(IN) :: ndom
    INTEGER(I4B), INTENT(IN) :: link(n)
  END FUNCTION GetSmallestDomain
  MODULE SUBROUTINE AddNodeToDomain(new, nod, idom, lkend, levst, link, &
    nodes, marker)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: new
    INTEGER(I4B), INTENT(INOUT) :: nod
    INTEGER(I4B), INTENT(IN) :: idom
    INTEGER(I4B), INTENT(INOUT) :: lkend
    INTEGER(I4B), INTENT(INOUT) :: levst(:)
    INTEGER(I4B), INTENT(INOUT) :: link(:)
    INTEGER(I4B), INTENT(INOUT) :: nodes(:)
    INTEGER(I4B), INTENT(INOUT) :: marker(:)
  END SUBROUTINE AddNodeToDomain
  MODULE SUBROUTINE GetDomainCenter(n, nsiz, ja, ia, init, mask, maskval, &
    riord, levels, center, iwk)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: n
    INTEGER(I4B), INTENT(IN) :: nsiz
    INTEGER(I4B), INTENT(INOUT) :: init
    INTEGER(I4B), INTENT(IN) :: maskval
    INTEGER(I4B), INTENT(OUT) :: center
    INTEGER(I4B), INTENT(IN) :: ja(:)
    INTEGER(I4B), INTENT(IN) :: ia(:)
    INTEGER(I4B), INTENT(INOUT) :: mask(:)
    INTEGER(I4B), INTENT(INOUT) :: riord(:)
    INTEGER(I4B), INTENT(INOUT) :: levels(:)
    INTEGER(I4B), INTENT(INOUT) :: iwk(:)
  END SUBROUTINE GetDomainCenter
END INTERFACE

!----------------------------------------------------------------------------
!                                  CSRPermuteConnectedComponents@GraphMethods
!----------------------------------------------------------------------------

!> author: Laura C. Dutto
! date: 1992-07
! summary: Reorder a matrix by its connected components
!
! Finds the connected components of a square matrix in CSR format, and
! permutes the matrix. The new matrix is block diagonal, with one block for
! each component.
!
! Two nodes `i` and `j` are in the same component if there is a path between
! them. The direction of the elements does not matter. These are the weakly
! connected components, not the strongly connected ones.
!
! A row is isolated if it has only a diagonal element, and no other row uses
! its column. All isolated rows form one component, the last one.
!
! The matrix can already be block diagonal on entry. Then the routine finds
! the components of each block. For one block, set `nbloc = 1`,
! `nsbloc(0) = 0` and `nsbloc(1) = n`. A block must have at least one row.
!
! `nw` must be at least `n + nbloc*(b + m + 1) + n + 1`. Here `b` is the size
! of the largest block, and `m` is `MAX(nblcmx, 20)`. It must also be at least
! `2*n + 2 + k*nnz`. Here `nnz` is the number of elements, and `k` is 3 if
! `job` is 1, and 1 otherwise.
!
! Changes:
!
!   - 1994-03: Updated by Laura C. Dutto
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Do not write outside of `izs` if `nw` is too small
!   - 2026-12-20: Accept blocks with one element
!   - 2026-12-20: Accept rows without a diagonal element
!   - 2026-12-20: `nblcmx` can be the exact number of components
!   - 2026-12-20: Renamed from `blccnx`
!   - 2026-12-20: Write the output with `Display`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRPermuteConnectedComponents_test_1.F90)
!
! See also: [[CSRGetConnectedComponents]], [[CSRGetBlockSize]], [[CSRPermute]]

INTERFACE
  MODULE SUBROUTINE CSRPermuteConnectedComponents(n, nbloc, nblcmx, nsbloc, &
    job, lpw, amat, ja, ia, iout, ier, izs, nw)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    INTEGER(I4B), INTENT(INOUT) :: nbloc
    !! number of diagonal blocks, on entry and on return
    INTEGER(I4B), INTENT(IN) :: nblcmx
    !! largest number of components
    INTEGER(I4B), INTENT(INOUT) :: nsbloc(0:nblcmx)
    !! last row of each block. `nsbloc(0)` is 0.
    INTEGER(I4B), INTENT(IN) :: job
    !! 1 to permute the elements too.
    !! Other values only permute the pattern.
    INTEGER(I4B), INTENT(INOUT) :: lpw(n)
    !! permutation. On entry, use `1, 2, ..., n` if there is no earlier one.
    !! On return, the routine has added its own permutation.
    !! Row `i` is now row `lpw(i)`.
    REAL(DFP), INTENT(INOUT) :: amat(:)
    !! elements of the matrix
    INTEGER(I4B), INTENT(INOUT) :: ja(:)
    !! column indices of the elements
    INTEGER(I4B), INTENT(INOUT) :: ia(n + 1)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(IN) :: iout
    !! unit for messages, from 1 to 99. Other values give no messages.
    INTEGER(I4B), INTENT(OUT) :: ier
    !! 0 on success, and negative on an error.
    !! The matrix and the blocks do not change if there is an error.
    INTEGER(I4B), INTENT(IN) :: nw
    !! size of `izs`
    INTEGER(I4B), INTENT(INOUT) :: izs(nw)
    !! integer work array
  END SUBROUTINE CSRPermuteConnectedComponents
END INTERFACE

!----------------------------------------------------------------------------
!                                      CSRGetConnectedComponents@GraphMethods
!----------------------------------------------------------------------------

!> author: Laura C. Dutto
! date: 1992-07
! summary: Find the connected components of a matrix
!
! Finds the connected components of a square matrix in CSR format. The routine
! does not change the matrix.
!
! Two nodes `i` and `j` are in the same component if there is a path between
! them. The direction of the elements does not matter. These are the weakly
! connected components, not the strongly connected ones.
!
! A row is isolated if it has only a diagonal element, and no other row uses
! its column. All isolated rows form one component, the last one.
!
! The matrix can be a diagonal block of a larger matrix. Then `icol0` is the
! number of columns before this block.
!
! Changes:
!
!   - 1994-03: Updated by Laura C. Dutto
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Accept rows without a diagonal element
!   - 2026-12-20: `mxccnx` can be the exact number of components
!   - 2026-12-20: Renamed from `cconex`
!   - 2026-12-20: Write the output with `Display`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetConnectedComponents_test_1.F90)
!
! See also: [[CSRPermuteConnectedComponents]], [[CSRGetBlockSize]]

INTERFACE
  MODULE SUBROUTINE CSRGetConnectedComponents(n, icol0, mxccnx, lccnex, kpw, &
    ia, ja, mark, iout, ier)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    INTEGER(I4B), INTENT(IN) :: icol0
    !! number of columns before the first one. It is usually 0.
    INTEGER(I4B), INTENT(INOUT) :: mxccnx
    !! On entry, it is the largest number of components.
    !! On return, it is the number of components.
    INTEGER(I4B), INTENT(INOUT) :: lccnex(0:mxccnx)
    !! `lccnex(k)` is the position in `kpw` of the last node of component `k`.
    !! `lccnex(0)` is the number of components.
    INTEGER(I4B), INTENT(INOUT) :: kpw(n)
    !! nodes of the first component, then of the second, and so on
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column indices of the elements
    INTEGER(I4B), INTENT(INOUT) :: mark(n)
    !! component of each node
    INTEGER(I4B), INTENT(IN) :: iout
    !! unit for messages, from 1 to 99. Other values give no messages.
    INTEGER(I4B), INTENT(OUT) :: ier
    !! 0 on success, and -1 on an error
  END SUBROUTINE CSRGetConnectedComponents
END INTERFACE

INTERFACE
  MODULE SUBROUTINE RelabelComponent(n, mccnex, iccnex, mark, ncount)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: iccnex
    INTEGER(I4B), INTENT(INOUT) :: mark
    INTEGER(I4B), INTENT(IN) :: mccnex
    INTEGER(I4B), INTENT(IN) :: n
    INTEGER(I4B), INTENT(OUT) :: ncount
    DIMENSION mark(n)
  END SUBROUTINE RelabelComponent
  MODULE SUBROUTINE AppendComponent(n, mccnex, iccnex, indx, kpw, mark)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: iccnex
    INTEGER(I4B), INTENT(INOUT) :: indx
    INTEGER(I4B), INTENT(INOUT) :: kpw
    INTEGER(I4B), INTENT(INOUT) :: mark
    INTEGER(I4B), INTENT(IN) :: mccnex
    INTEGER(I4B), INTENT(IN) :: n
    DIMENSION kpw(:)
    DIMENSION mark(n)
  END SUBROUTINE AppendComponent
  MODULE SUBROUTINE GetBlockComponents(n, nbloc, nblcmx, nsbloc, lpw, kpw, &
    ia, ja, mark, mxccex, lccnex, mxptbl, iout, ier)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: ia
    INTEGER(I4B), INTENT(OUT) :: ier
    INTEGER(I4B), INTENT(IN) :: iout
    INTEGER(I4B), INTENT(IN) :: ja
    INTEGER(I4B), INTENT(INOUT) :: kpw
    INTEGER(I4B), INTENT(INOUT) :: lccnex
    INTEGER(I4B), INTENT(INOUT) :: lpw
    INTEGER(I4B), INTENT(INOUT) :: mark
    INTEGER(I4B), INTENT(IN) :: mxccex
    INTEGER(I4B), INTENT(IN) :: mxptbl
    INTEGER(I4B), INTENT(IN) :: n
    INTEGER(I4B), INTENT(IN) :: nblcmx
    INTEGER(I4B), INTENT(INOUT) :: nbloc
    INTEGER(I4B), INTENT(INOUT) :: nsbloc
    DIMENSION lpw(n), kpw(mxptbl*nbloc), ia(n + 1), ja(:), lccnex((mxccex + &
      1)*nbloc)
    DIMENSION nsbloc(0:nblcmx)
    DIMENSION mark(n)
  END SUBROUTINE GetBlockComponents
  MODULE SUBROUTINE CopyIntVector(n, ix, iy)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: ix
    INTEGER(I4B), INTENT(INOUT) :: iy
    INTEGER(I4B), INTENT(IN) :: n
    DIMENSION ix(n)
    DIMENSION iy(n)
  END SUBROUTINE CopyIntVector
  MODULE SUBROUTINE ComposePermutation(n, lpw0, lpw1)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(INOUT) :: lpw0
    INTEGER(I4B), INTENT(IN) :: lpw1
    INTEGER(I4B), INTENT(IN) :: n
    DIMENSION lpw0(n)
    DIMENSION lpw1(n)
  END SUBROUTINE ComposePermutation
  MODULE SUBROUTINE InvertPermutation(n, lpw, kpw)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(INOUT) :: kpw
    INTEGER(I4B), INTENT(IN) :: lpw
    INTEGER(I4B), INTENT(IN) :: n
    DIMENSION lpw(n)
    DIMENSION kpw(n)
  END SUBROUTINE InvertPermutation
  MODULE SUBROUTINE SetIdentityPermutation(n, lpw)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(INOUT) :: lpw
    INTEGER(I4B), INTENT(IN) :: n
    DIMENSION lpw(n)
  END SUBROUTINE SetIdentityPermutation
  MODULE SUBROUTINE ZeroIntVector(m, nmot)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(INOUT) :: m
    INTEGER(I4B), INTENT(IN) :: nmot
    DIMENSION m(nmot)
  END SUBROUTINE ZeroIntVector
  MODULE SUBROUTINE ScaleShiftIntVector(n, nalpha, nbeta, ia)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: n
    INTEGER(I4B), INTENT(IN) :: nalpha
    INTEGER(I4B), INTENT(IN) :: nbeta
    INTEGER(I4B), INTENT(INOUT) :: ia(n)
  END SUBROUTINE ScaleShiftIntVector
END INTERFACE

END MODULE Sparsekit_GraphMethods
