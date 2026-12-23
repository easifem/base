! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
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
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

SUBMODULE(CSRMatrix_ReorderingMethods) Methods
USE BaseMethod
USE Sparsekit_GraphMethods, ONLY: GetCuthillMcKeeOrdering
USE Sparsekit_GraphMethods, ONLY: GetMulticolorOrdering
USE Sparsekit_GraphMethods, ONLY: ReversePermutation
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                              NestedDissect
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_NestedDissect
#ifdef USE_METIS
INTEGER(I4B) :: nrow, nnz, ii, jj, kk, nbr, ll
INTEGER(I4B), ALLOCATABLE :: XADJ(:), ADJNCY(:)
#ifdef DEBUG_VER
INTEGER(I4B) :: ncol
#endif

nrow = SIZE(csrMat, 1)

! Metis needs the graph of a square matrix (easifem/base#1020)
#ifdef DEBUG_VER
ncol = SIZE(csrMat, 2)
IF (nrow .NE. ncol) THEN
  CALL ErrorMsg( &
    msg="The matrix should be square, but nrow = "//ToString(nrow)// &
    " and ncol = "//ToString(ncol), &
    file=__FILE__, routine="csrMat_NestedDissect()", line=__LINE__, &
    unitno=stderr)
  RETURN
END IF
#endif

nnz = getNNZ(csrMat)
CALL REALLOCATE(XADJ, nrow + 1, ADJNCY, nnz)
CALL REALLOCATE(reorder%PERM, nrow, reorder%IPERM, nrow)
reorder%name = 'NodeND'
XADJ(1) = 1
kk = 0
DO ii = 1, nrow
  nbr = 0
  DO jj = csrMat%csr%IA(ii), csrMat%csr%IA(ii + 1) - 1
    ll = csrMat%csr%JA(jj)
    IF (ll .NE. ii) THEN
      nbr = nbr + 1
      kk = kk + 1
      ADJNCY(kk) = ll
    END IF
  END DO
  XADJ(ii + 1) = XADJ(ii) + nbr
END DO
ll = XADJ(SIZE(xadj)) - 1
CALL MetisNodeND(XADJ=XADJ, ADJNCY=ADJNCY(1:ll), PERM=reorder%PERM, &
  & IPERM=reorder%IPERM)
IF (ALLOCATED(XADJ)) DEALLOCATE (XADJ)
IF (ALLOCATED(ADJNCY)) DEALLOCATE (ADJNCY)
#else
CALL ErrorMsg( &
  msg="easifemBase is built without Metis (USE_METIS)", &
  file=__FILE__, routine="csrMat_NestedDissect()", line=__LINE__, &
  unitno=stderr)
STOP
#endif
END PROCEDURE csrMat_NestedDissect

!----------------------------------------------------------------------------
!                                                           InitiateOrdering
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Set the name and allocate the arrays of an ordering
!
! If the matrix is not square, the routine prints an error, `isok` is false
! and `reorder` is empty.

SUBROUTINE InitiateOrdering(reorder, csrMat, name, isok)
  TYPE(SparseMatrixReOrdering_), INTENT(INOUT) :: reorder
  !! ordering
  TYPE(CSRMatrix_), INTENT(IN) :: csrMat
  !! matrix, it should be square
  CHARACTER(*), INTENT(IN) :: name
  !! name of the ordering
  LOGICAL(LGT), INTENT(OUT) :: isok
  !! true if the matrix is square

  INTEGER(I4B) :: nrow, ncol

  nrow = SIZE(csrMat, 1)
  ncol = SIZE(csrMat, 2)
  isok = nrow .EQ. ncol

  IF (isok) THEN
    reorder%name = name
    CALL Reallocate(reorder%PERM, nrow, reorder%IPERM, nrow)
    RETURN
  END IF

  reorder%name = ""
  IF (ALLOCATED(reorder%PERM)) DEALLOCATE (reorder%PERM)
  IF (ALLOCATED(reorder%IPERM)) DEALLOCATE (reorder%IPERM)
  CALL ErrorMsg( &
    msg="The matrix should be square, but nrow = "//ToString(nrow)// &
    " and ncol = "//ToString(ncol)//". The ordering is "//name, &
    file=__FILE__, routine="InitiateOrdering()", line=__LINE__, &
    unitno=stderr)
END SUBROUTINE InitiateOrdering

!----------------------------------------------------------------------------
!                                                        ReverseCuthillMcKee
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_ReverseCuthillMcKee
INTEGER(I4B) :: n, ii
LOGICAL(LGT) :: isok
INTEGER(I4B), ALLOCATABLE :: mask(:), degree(:)

CALL InitiateOrdering(reorder=reorder, csrMat=csrMat, name="RCM", isok=isok)
IF (.NOT. isok) RETURN

n = SIZE(csrMat, 1)
ALLOCATE (mask(n), degree(n))
CALL GetCuthillMcKeeOrdering(n, csrMat%csr%JA, csrMat%csr%IA, &
                             reorder%PERM, mask, degree)
CALL ReversePermutation(n, reorder%PERM)

DO ii = 1, n
  reorder%IPERM(reorder%PERM(ii)) = ii
END DO
END PROCEDURE csrMat_ReverseCuthillMcKee

!----------------------------------------------------------------------------
!                                                         MulticolorOrdering
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_MulticolorOrdering
INTEGER(I4B) :: n, ii, maxcol, ncolor0, ierr
LOGICAL(LGT) :: isok
INTEGER(I4B), ALLOCATABLE :: colors(:), ptr(:)

IF (PRESENT(ncolor)) ncolor = 0
IF (PRESENT(colorPtr)) THEN
  IF (ALLOCATED(colorPtr)) DEALLOCATE (colorPtr)
END IF

CALL InitiateOrdering(reorder=reorder, csrMat=csrMat, name="MULTICOLOR", &
                      isok=isok)
IF (.NOT. isok) RETURN

n = SIZE(csrMat, 1)

! The greedy algorithm needs at most one color more than the largest number
! of neighbours
maxcol = 1
DO ii = 1, n
  maxcol = MAX(maxcol, csrMat%csr%IA(ii + 1) - csrMat%csr%IA(ii) + 1)
END DO
ALLOCATE (colors(n), ptr(maxcol + 1))

! On entry, IPERM is the order in which the routine visits the rows
reorder%IPERM = [(ii, ii=1, n)]
CALL GetMulticolorOrdering(n, csrMat%csr%JA, csrMat%csr%IA, ncolor0, &
                           colors, ptr, reorder%IPERM, maxcol, ierr)

DO ii = 1, n
  reorder%PERM(reorder%IPERM(ii)) = ii
END DO

IF (PRESENT(ncolor)) ncolor = ncolor0
IF (PRESENT(colorPtr)) colorPtr = ptr(1:ncolor0 + 1)
END PROCEDURE csrMat_MulticolorOrdering

!----------------------------------------------------------------------------
!                                                                   Display
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_reorderDisplay
INTEGER(I4B) :: I
I = INPUT(Default=stdout, Option=unitNo)
CALL Display(msg, unitNo=I)
CALL Display(obj%name, "# NAME : ", unitNo=I)

! PERM and IPERM wait on the line; the blank text writes them together
CALL Display(obj%PERM, msg="PERM=", unitNo=I, full=.TRUE., advance="NO")
CALL Display(obj%IPERM, msg="IPERM=", unitNo=I, full=.TRUE., advance="NO")
CALL Display(" ", unitNo=I, advance=.TRUE.)
CALL BlankLines(unitNo=I)
END PROCEDURE csrMat_reorderDisplay

!----------------------------------------------------------------------------
!                                                                 Permute
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_Permute2
ans = Permute(obj=obj, rowPERM=rowPERM%IPERM, colPERM=colPERM%IPERM, &
  & isValues=.TRUE.)
END PROCEDURE csrMat_Permute2

!----------------------------------------------------------------------------
!                                                              PermuteVector
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_PermuteVector
INTEGER(I4B) :: ii, n
LOGICAL(LGT) :: isok, isInverse0

n = 0
isok = ALLOCATED(reorder%PERM)
IF (isok) n = SIZE(reorder%PERM)
isok = isok .AND. SIZE(x) .EQ. n .AND. SIZE(y) .GE. n

IF (.NOT. isok) THEN
  CALL ErrorMsg( &
    msg="reorder is empty, or the size of x or y is wrong. SIZE(PERM) = "// &
    ToString(n)//", SIZE(x) = "//ToString(SIZE(x))//", SIZE(y) = "// &
    ToString(SIZE(y)), &
    file=__FILE__, routine="csrMat_PermuteVector()", line=__LINE__, &
    unitno=stderr)
  RETURN
END IF

isInverse0 = Input(default=.FALSE., option=isInverse)

IF (isInverse0) THEN
  DO ii = 1, n
    y(reorder%PERM(ii)) = x(ii)
  END DO
ELSE
  DO ii = 1, n
    y(ii) = x(reorder%PERM(ii))
  END DO
END IF
END PROCEDURE csrMat_PermuteVector

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
