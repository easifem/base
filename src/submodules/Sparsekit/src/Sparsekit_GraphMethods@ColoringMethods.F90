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
! summary: Colorings and independent sets
!
! The interfaces in `Sparsekit_GraphMethods.F90` document each routine.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Moved to a submodule of `Sparsekit_GraphMethods`

SUBMODULE(Sparsekit_GraphMethods) ColoringMethods
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                       GetMulticolorOrdering
!----------------------------------------------------------------------------

MODULE PROCEDURE GetMulticolorOrdering
INTEGER(I4B) :: icol
INTEGER(I4B) :: ii
INTEGER(I4B) :: mcol
INTEGER(I4B) :: kol
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: mycol

ierr = 0
DO j = 1, n
  kolrs(j) = 0
END DO
DO j = 1, maxcol
  il(j) = 0
END DO
ncol = 0
! scan all nodes
DO ii = 1, n
  i = iord(ii)
  ! look at adjacent nodes to determine colors already assigned
  mcol = 0
  DO k = ia(i), ia(i + 1) - 1
    j = ja(k)
    icol = kolrs(j)
    IF (icol .NE. 0) THEN
      mcol = MAX(mcol, icol)
      ! il used as temporary to record already assigned colors.
      il(icol) = 1
    END IF
  END DO
  ! taken colors determined. scan il until a slot opens up.
  mycol = 1
  repeat_from_3_1: DO
    IF (il(mycol) .EQ. 1) THEN
      mycol = mycol + 1
      IF (mycol .GT. maxcol) THEN
        ierr = 1
        RETURN
      END IF
      IF (mycol .LE. mcol) THEN
        CYCLE repeat_from_3_1
      END IF
    END IF
    EXIT repeat_from_3_1
  END DO repeat_from_3_1
  ! reset il to zero for next nodes
  DO j = 1, mcol
    il(j) = 0
  END DO
  ! assign color and update number of colors so far
  kolrs(i) = mycol
  ncol = MAX(ncol, mycol)
END DO
! every node has now been colored. Count nodes of each color
DO j = 1, n
  kol = kolrs(j) + 1
  il(kol) = il(kol) + 1
END DO
! set pointers il
il(1) = 1
DO j = 1, ncol
  il(j + 1) = il(j) + il(j + 1)
END DO
! set iord
DO j = 1, n
  kol = kolrs(j)
  iord(j) = il(kol)
  il(kol) = il(kol) + 1
END DO
! shift il back
DO j = ncol, 1, -1
  il(j + 1) = il(j)
END DO
il(1) = 1
RETURN
ierr = 1
RETURN
END PROCEDURE GetMulticolorOrdering

!----------------------------------------------------------------------------
!                                                           GetIndependentSet
!----------------------------------------------------------------------------

MODULE PROCEDURE GetIndependentSet
INTEGER(I4B) :: ipos
INTEGER(I4B) :: nummat
INTEGER(I4B) :: j
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2
INTEGER(I4B) :: nod
INTEGER(I4B) :: k
INTEGER(I4B) :: mat

DO j = 1, n
  iord(j) = 0
END DO
nummat = 1
IF (.NOT. sym) nummat = 2
! iord used as a marker
nset = 0
DO nod = 1, n
  skip_to_12_1: BLOCK
    IF (iord(nod) .NE. 0) THEN
      EXIT skip_to_12_1
    END IF
    nset = nset + 1
    iord(nod) = 1
    ! visit all neighbors of the current node
    ipos = 0
    DO mat = 1, nummat
      DO k = ia(ipos + nod), ia(ipos + nod + 1) - 1
        j = ja(k)
        IF (j .NE. nod) iord(j) = 2
      END DO
      ipos = iptr - 1
    END DO
  END BLOCK skip_to_12_1
  CONTINUE
END DO
! get permutation
k1 = 0
k2 = nset
DO j = 1, n
  IF (iord(j) .EQ. 1) THEN
    k1 = k1 + 1
    k = k1
  ELSE
    k2 = k2 + 1
    k = k2
  END IF
  riord(k) = j
  iord(j) = k
END DO
RETURN
END PROCEDURE GetIndependentSet

!----------------------------------------------------------------------------
!                                                   GetIndependentSetByDegree
!----------------------------------------------------------------------------

MODULE PROCEDURE GetIndependentSetByDegree
INTEGER(I4B) :: ii
INTEGER(I4B) :: imat
INTEGER(I4B) :: iptrm1
INTEGER(I4B) :: mat
INTEGER(I4B) :: j
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2
INTEGER(I4B) :: nummat
INTEGER(I4B) :: nod
INTEGER(I4B) :: k
INTEGER(I4B) :: ipos

! use the transposed matrix too if the pattern is not symmetric
IF (sym) THEN
  nummat = 1
ELSE
  nummat = 2
END IF
iptrm1 = iptr - 1
! initialize arrays
DO j = 1, n
  iord(j) = j
  riord(j) = j
  iw(j) = 0
END DO
! initialize degrees of all nodes
ipos = 0
DO imat = 1, nummat
  DO j = 1, n
    iw(j) = iw(j) + ia(ipos + j + 1) - ia(ipos + j)
  END DO
  ipos = iptrm1
END DO
! call HeapSort -- sorts nodes in increasing degree.
CALL HeapSort(iw, iord, riord, n, n)
! weights no longer needed -- use iw to store order of traversal.
DO j = 1, n
  iw(n - j + 1) = iord(j)
  iord(j) = 0
END DO
! iord used as a marker
nset = 0
DO ii = 1, n
  nod = iw(ii)
  skip_to_12_1: BLOCK
    IF (iord(nod) .NE. 0) THEN
      EXIT skip_to_12_1
    END IF
    nset = nset + 1
    iord(nod) = 1
    ! visit all neighbors of the current node
    ipos = 0
    DO mat = 1, nummat
      DO k = ia(ipos + nod), ia(ipos + nod + 1) - 1
        j = ja(k)
        IF (j .NE. nod) iord(j) = 2
      END DO
      ipos = iptrm1
    END DO
  END BLOCK skip_to_12_1
  CONTINUE
END DO
! get permutation
k1 = 0
k2 = nset
DO j = 1, n
  IF (iord(j) .EQ. 1) THEN
    k1 = k1 + 1
    k = k1
  ELSE
    k2 = k2 + 1
    k = k2
  END IF
  riord(k) = j
  iord(j) = k
END DO
RETURN
END PROCEDURE GetIndependentSetByDegree

!----------------------------------------------------------------------------
!                                                  GetIndependentSetMinDegree
!----------------------------------------------------------------------------

MODULE PROCEDURE GetIndependentSetMinDegree
INTEGER(I4B) :: ichild
INTEGER(I4B) :: imat
INTEGER(I4B) :: iptrm1
INTEGER(I4B) :: j
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2
INTEGER(I4B) :: nummat
INTEGER(I4B) :: nod
INTEGER(I4B) :: k
INTEGER(I4B) :: ipos
INTEGER(I4B) :: i
INTEGER(I4B) :: last
INTEGER(I4B) :: lastlast
INTEGER(I4B) :: jold
INTEGER(I4B) :: jnew
INTEGER(I4B) :: jo
INTEGER(I4B) :: jn

! use the transposed matrix too if the pattern is not symmetric
IF (sym) THEN
  nummat = 1
ELSE
  nummat = 2
END IF
iptrm1 = iptr - 1
! initialize arrays
DO j = 1, n
  iord(j) = j
  riord(j) = j
  iw(j) = 0
END DO
! initialize degrees of all nodes
ipos = 0
DO imat = 1, nummat
  DO j = 1, n
    iw(j) = iw(j) + ia(ipos + j + 1) - ia(ipos + j)
  END DO
  ipos = iptrm1
END DO
! start by constructing a heap
DO i = n/2, 1, -1
  j = i
  CALL FixMinHeap(iw, iord, riord, j, j, n)
END DO
! main loop -- remove nodes one by one.
last = n
nset = 0
repeat_from_3_3: DO
  CONTINUE
  lastlast = last
  nod = iord(1)
  ! move first element to end
  CALL MoveBackMinHeap(iw, iord, riord, last)
  last = last - 1
  nset = nset + 1
  ! scan all neighbors of accepted node -- move them to back
  ipos = 0
  DO imat = 1, nummat
    DO k = ia(ipos + nod), ia(ipos + nod + 1) - 1
      jold = ja(k)
      jnew = riord(jold)
      skip_to_5_1: BLOCK
        IF (jold .EQ. nod .OR. jnew .GT. last) THEN
          EXIT skip_to_5_1
        END IF
        iw(jnew) = -1
        CALL InsertMinHeap(iw, iord, riord, jnew, ichild, jnew)
        CALL MoveBackMinHeap(iw, iord, riord, last)
        last = last - 1
      END BLOCK skip_to_5_1
      CONTINUE
    END DO
    ipos = iptrm1
  END DO
  ! update the degree of each edge
  DO k = last + 1, lastlast - 1
    jold = iord(k)
    ! scan the neighbors of current node
    ipos = 0
    DO imat = 1, nummat
      DO i = ia(ipos + jold), ia(ipos + jold + 1) - 1
        jo = ja(i)
        jn = riord(jo)
        ! consider this node only if it has not been moved
        skip_to_61_2: BLOCK
          IF (jn .GT. last) THEN
            EXIT skip_to_61_2
          END IF
          ! update degree of this neighbor
          iw(jn) = iw(jn) - 1
          ! and fix the heap accordingly
          CALL InsertMinHeap(iw, iord, riord, jn, ichild, jn)
        END BLOCK skip_to_61_2
        CONTINUE
      END DO
      ipos = iptrm1
    END DO
  END DO
  ! stopping test -- end of the main loop
  IF (last .GT. 1) THEN
    CYCLE repeat_from_3_3
  END IF
  EXIT repeat_from_3_3
END DO repeat_from_3_3
nset = nset + last
! rescan all nodes one more time to determine the permutations
k1 = 0
k2 = nset
DO j = n, 1, -1
  IF (iw(j) .GE. 0) THEN
    k1 = k1 + 1
    k = k1
  ELSE
    k2 = k2 + 1
    k = k2
  END IF
  riord(k) = iord(j)
END DO
DO j = 1, n
  iord(riord(j)) = j
END DO
RETURN
END PROCEDURE GetIndependentSetMinDegree

!----------------------------------------------------------------------------
!                                                GetIndependentSetVertexCover
!----------------------------------------------------------------------------

MODULE PROCEDURE GetIndependentSetVertexCover
INTEGER(I4B) :: ideg
INTEGER(I4B) :: imat
INTEGER(I4B) :: iptrm1
INTEGER(I4B) :: nnz
INTEGER(I4B) :: j
INTEGER(I4B) :: nummat
INTEGER(I4B) :: nod
INTEGER(I4B) :: k
INTEGER(I4B) :: ipos
INTEGER(I4B) :: i
INTEGER(I4B) :: jold
INTEGER(I4B) :: jnew

! use the transposed matrix too if the pattern is not symmetric
IF (sym) THEN
  nummat = 1
ELSE
  nummat = 2
END IF
iptrm1 = iptr - 1
! initialize arrays
DO j = 1, n
  riord(j) = j
  iord(j) = j
  iw(j) = 0
END DO
! initialize degrees of all nodes
nnz = 0
ipos = 0
DO imat = 1, nummat
  DO j = 1, n
    ! a diagonal element is not a connection
    ideg = COUNT(ja(ia(ipos + j):ia(ipos + j + 1) - 1) .NE. j)
    iw(j) = iw(j) + ideg
    nnz = nnz + ideg
  END DO
  ipos = iptrm1
END DO
! start by constructing a Max heap
DO i = n/2, 1, -1
  j = i
  CALL FixMaxHeap(iw, riord, iord, j, j, n)
END DO
nset = n
! main loop -- remove nodes one by one.
! nnz is the number of remaining connections. The test of nset is necessary if
! the pattern is not symmetric, but sym is true.
DO WHILE (nnz .GT. 0 .AND. nset .GT. 1)
  nod = riord(1)
  ! move first element to end
  CALL MoveBackMaxHeap(iw, riord, iord, nset)
  nnz = nnz - iw(nset)
  nset = nset - 1
  ! scan all neighbors of accepted node
  ipos = 0
  DO imat = 1, nummat
    DO k = ia(ipos + nod), ia(ipos + nod + 1) - 1
      jold = ja(k)
      jnew = iord(jold)
      skip_to_5_1: BLOCK
        IF (jold .EQ. nod .OR. jnew .GT. nset) THEN
          EXIT skip_to_5_1
        END IF
        iw(jnew) = iw(jnew) - 1
        nnz = nnz - 1
        CALL FixMaxHeap(iw, riord, iord, jnew, jnew, nset)
      END BLOCK skip_to_5_1
      CONTINUE
    END DO
    ipos = iptrm1
  END DO
END DO
RETURN
END PROCEDURE GetIndependentSetVertexCover

!----------------------------------------------------------------------------
!                                                                    HeapSort
!----------------------------------------------------------------------------

MODULE PROCEDURE HeapSort
INTEGER(I4B) :: i
INTEGER(I4B) :: last
INTEGER(I4B) :: j
INTEGER(I4B) :: jlast

! Heap sort algorithm
! build heap
DO i = n/2, 1, -1
  j = i
  CALL FixMinHeap(a, ind, rind, j, j, n)
END DO
! done -- now remove keys one by one
jlast = MAX(2, n - ncut + 1)
DO last = n, jlast, -1
  CALL MoveBackMinHeap(a, ind, rind, last)
END DO
RETURN
END PROCEDURE HeapSort

!----------------------------------------------------------------------------
!                                                                  FixMinHeap
!----------------------------------------------------------------------------

MODULE PROCEDURE FixMinHeap
INTEGER(I4B) :: ikey
INTEGER(I4B) :: child
INTEGER(I4B) :: lchild
INTEGER(I4B) :: rchild
INTEGER(I4B) :: xkey

xkey = a(jkey)
ikey = ind(jkey)
lchild = 2*vacant
repeat_from_1_1: DO
  ! the vacant position has no children
  IF (lchild .GT. last) EXIT repeat_from_1_1
  rchild = lchild + 1
  child = lchild
  IF (rchild .LE. last) THEN
    IF (a(rchild) .LT. a(child)) child = rchild
  END IF
  IF (xkey .LE. a(child)) THEN
    CONTINUE
    a(vacant) = xkey
    ind(vacant) = ikey
    rind(ikey) = vacant
    RETURN
  END IF
  a(vacant) = a(child)
  ind(vacant) = ind(child)
  rind(ind(vacant)) = vacant
  vacant = child
  lchild = 2*vacant
  IF (lchild .LE. last) THEN
    CYCLE repeat_from_1_1
  END IF
  EXIT repeat_from_1_1
END DO repeat_from_1_1
CONTINUE
a(vacant) = xkey
ind(vacant) = ikey
rind(ikey) = vacant
RETURN
END PROCEDURE FixMinHeap

!----------------------------------------------------------------------------
!                                                               InsertMinHeap
!----------------------------------------------------------------------------

MODULE PROCEDURE InsertMinHeap
INTEGER(I4B) :: parent
INTEGER(I4B) :: xkey
INTEGER(I4B) :: ikey

xkey = a(jkey)
ikey = ind(jkey)
a(node) = xkey
ind(node) = ikey
rind(ikey) = node
IF (node .LE. 1) RETURN
child = node
repeat_from_1_1: DO
  parent = child/2
  IF (a(parent) .LE. a(child)) THEN
    CONTINUE
    RETURN
  END IF
  CALL SwapHeapItems(a, ind, rind, child, parent)
  child = parent
  IF (child .GT. 1) THEN
    CYCLE repeat_from_1_1
  END IF
  EXIT repeat_from_1_1
END DO repeat_from_1_1
CONTINUE
RETURN
END PROCEDURE InsertMinHeap

!----------------------------------------------------------------------------
!                                                               SwapHeapItems
!----------------------------------------------------------------------------

MODULE PROCEDURE SwapHeapItems
INTEGER(I4B) :: tmp
INTEGER(I4B) :: itmp

tmp = a(i)
itmp = ind(i)
a(i) = a(j)
ind(i) = ind(j)
a(j) = tmp
ind(j) = itmp
rind(ind(j)) = j
rind(ind(i)) = i
RETURN
END PROCEDURE SwapHeapItems

!----------------------------------------------------------------------------
!                                                             MoveBackMinHeap
!----------------------------------------------------------------------------

MODULE PROCEDURE MoveBackMinHeap
INTEGER(I4B) :: imin
INTEGER(I4B) :: vacant
INTEGER(I4B) :: xmin

! moves the front key to the back and inserts the last
! one back in from the top
vacant = 1
xmin = a(vacant)
imin = ind(vacant)
CALL FixMinHeap(a, ind, rind, last, vacant, last - 1)
a(last) = xmin
ind(last) = imin
rind(ind(last)) = last
RETURN
END PROCEDURE MoveBackMinHeap

!----------------------------------------------------------------------------
!                                                                  FixMaxHeap
!----------------------------------------------------------------------------

MODULE PROCEDURE FixMaxHeap
INTEGER(I4B) :: ikey
INTEGER(I4B) :: child
INTEGER(I4B) :: lchild
INTEGER(I4B) :: rchild
INTEGER(I4B) :: xkey

! inserts a key (key and companion index) at the vacant position
! in a max heap
xkey = a(jkey)
ikey = ind(jkey)
lchild = 2*vacant
repeat_from_1_1: DO
  ! the vacant position has no children
  IF (lchild .GT. last) EXIT repeat_from_1_1
  rchild = lchild + 1
  child = lchild
  IF (rchild .LE. last) THEN
    IF (a(rchild) .GT. a(child)) child = rchild
  END IF
  IF (xkey .GE. a(child)) THEN
    CONTINUE
    a(vacant) = xkey
    ind(vacant) = ikey
    rind(ikey) = vacant
    RETURN
  END IF
  a(vacant) = a(child)
  ind(vacant) = ind(child)
  rind(ind(vacant)) = vacant
  vacant = child
  lchild = 2*vacant
  IF (lchild .LE. last) THEN
    CYCLE repeat_from_1_1
  END IF
  EXIT repeat_from_1_1
END DO repeat_from_1_1
CONTINUE
a(vacant) = xkey
ind(vacant) = ikey
rind(ikey) = vacant
RETURN
END PROCEDURE FixMaxHeap

!----------------------------------------------------------------------------
!                                                               InsertMaxHeap
!----------------------------------------------------------------------------

MODULE PROCEDURE InsertMaxHeap
INTEGER(I4B) :: parent
INTEGER(I4B) :: xkey
INTEGER(I4B) :: ikey

xkey = a(jkey)
ikey = ind(jkey)
a(node) = xkey
ind(node) = ikey
rind(ikey) = node
IF (node .LE. 1) RETURN
child = node
repeat_from_1_1: DO
  parent = child/2
  IF (a(parent) .GE. a(child)) THEN
    CONTINUE
    RETURN
  END IF
  CALL SwapHeapItems(a, ind, rind, child, parent)
  child = parent
  IF (child .GT. 1) THEN
    CYCLE repeat_from_1_1
  END IF
  EXIT repeat_from_1_1
END DO repeat_from_1_1
CONTINUE
RETURN
END PROCEDURE InsertMaxHeap

!----------------------------------------------------------------------------
!                                                             MoveBackMaxHeap
!----------------------------------------------------------------------------

MODULE PROCEDURE MoveBackMaxHeap
INTEGER(I4B) :: imin
INTEGER(I4B) :: vacant
INTEGER(I4B) :: xmin

vacant = 1
xmin = a(vacant)
imin = ind(vacant)
CALL FixMaxHeap(a, ind, rind, last, vacant, last - 1)
a(last) = xmin
ind(last) = imin
rind(ind(last)) = last
RETURN
END PROCEDURE MoveBackMaxHeap

!----------------------------------------------------------------------------
!                                                     GetIndependentSetRandom
!----------------------------------------------------------------------------

MODULE PROCEDURE GetIndependentSetRandom
INTEGER(I4B) :: ii
INTEGER(I4B) :: ipos
INTEGER(I4B) :: iseed
INTEGER(I4B) :: nummat
INTEGER(I4B) :: j
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2
INTEGER(I4B) :: nod
INTEGER(I4B) :: k
INTEGER(I4B) :: mat

DO j = 1, n
  iord(j) = 0
END DO
! generate random permutation
iseed = 0
CALL GetRandomPermutation(n, riord, iseed)
nummat = 1
IF (.NOT. sym) nummat = 2
! iord used as a marker
nset = 0
DO ii = 1, n
  nod = riord(ii)
  skip_to_12_1: BLOCK
    IF (iord(nod) .NE. 0) THEN
      EXIT skip_to_12_1
    END IF
    nset = nset + 1
    iord(nod) = 1
    ! visit all neighbors of the current node
    ipos = 0
    DO mat = 1, nummat
      DO k = ia(ipos + nod), ia(ipos + nod + 1) - 1
        j = ja(k)
        IF (j .NE. nod) iord(j) = 2
      END DO
      ipos = iptr - 1
    END DO
  END BLOCK skip_to_12_1
  CONTINUE
END DO
! get permutation
k1 = 0
k2 = nset
DO j = 1, n
  IF (iord(j) .EQ. 1) THEN
    k1 = k1 + 1
    k = k1
  ELSE
    k2 = k2 + 1
    k = k2
  END IF
  riord(k) = j
  iord(j) = k
END DO
RETURN
END PROCEDURE GetIndependentSetRandom

!----------------------------------------------------------------------------
!                                                        GetRandomPermutation
!----------------------------------------------------------------------------

MODULE PROCEDURE GetRandomPermutation
REAL(DFP) :: random_value
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: itmp

DO j = 1, n
  iord(j) = j
END DO
DO i = 1, n
  CALL RANDOM_NUMBER(random_value)
  j = MODULO(MODULO(iseed, n) + INT(random_value*REAL(n, DFP)), n) + 1
  itmp = iord(i)
  iord(i) = iord(j)
  iord(j) = itmp
END DO
RETURN
END PROCEDURE GetRandomPermutation

END SUBMODULE ColoringMethods
