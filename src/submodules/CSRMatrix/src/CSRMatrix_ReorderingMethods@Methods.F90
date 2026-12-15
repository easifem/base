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
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
