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

!> author: Vikas Sharma, Ph. D.
! date: 14 July 2021
! summary: This submodule contains the methods for sparse matrix

SUBMODULE(CSRMatrix_DBCMethods) Methods
USE CSRMatrix_Method, ONLY: GetDiagonal, SIZE
USE Display_Method, ONLY: ToString
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: stderr

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_ApplyDBC
INTEGER(I4B) :: i, ii, jj, nrow, ncol, tdbcptrs
LOGICAL(LGT), ALLOCATABLE :: mask(:)
REAL(DFP), ALLOCATABLE :: diag_entries(:)

ASSOCIATE (IA => obj%csr%IA, JA => obj%csr%JA, A => obj%A)

  nrow = SIZE(obj, 1)
  ncol = SIZE(obj, 2)

#ifdef DEBUG_VER
  IF (nrow .NE. ncol) THEN
    CALL ErrorMsg(msg="matrix is not square: nrow = "//ToString(nrow)// &
                  ", ncol = "//ToString(ncol)// &
                  "; rows and columns in dbcptrs are zeroed", &
                  file=__FILE__, routine="csrMat_ApplyDBC()", &
                  line=__LINE__, unitno=stderr)
  END IF
#endif

  ! mask is indexed with row numbers (dbcPtrs) and column numbers (JA)
  ALLOCATE (mask(MAX(nrow, ncol)))
  mask = .FALSE.
  mask(dbcPtrs) = .TRUE.

  ! make row zeros

  tdbcptrs = SIZE(dbcPtrs)

  ! plain DO loops: ii is a shared scalar (easifem/base#1019)
  DO i = 1, tdbcptrs
    ii = dbcPtrs(i)
    A(IA(ii):IA(ii + 1) - 1) = 0.0_DFP
  END DO

  DO i = 1, nrow
    DO ii = IA(i), IA(i + 1) - 1
      IF (mask(JA(ii))) THEN
        A(ii) = 0.0_DFP
      END IF
    END DO
  END DO

  ! GetDiagonal finds and stores the diagonal positions in obj%csr
  IF (.NOT. obj%csr%isDiagStored) THEN
    CALL GetDiagonal(obj=obj, diag=diag_entries)
    DEALLOCATE (diag_entries)
  END IF

  ! idiag is 0 if the row does not store its diagonal entry
  DO i = 1, tdbcptrs
    jj = obj%csr%idiag(dbcPtrs(i))
    IF (jj .GT. 0) THEN
      A(jj) = 1.0_DFP
#ifdef DEBUG_VER
    ELSE
      CALL ErrorMsg(msg="row "//ToString(dbcPtrs(i))// &
                    " does not store its diagonal entry; "// &
                    "its diagonal is not set to one", &
                    file=__FILE__, routine="csrMat_ApplyDBC()", &
                    line=__LINE__, unitno=stderr)
#endif
    END IF
  END DO

  DEALLOCATE (mask)

END ASSOCIATE

END PROCEDURE csrMat_ApplyDBC

END SUBMODULE Methods
