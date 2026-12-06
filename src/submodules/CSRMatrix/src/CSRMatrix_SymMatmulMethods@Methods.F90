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

SUBMODULE(CSRMatrix_SymMatmulMethods) Methods
USE CSRMatrix_ConstructorMethods, ONLY: Initiate
#ifdef DEBUG_VER
USE Display_Method, ONLY: ToString
USE ErrorHandling, ONLY: Errormsg
USE GlobalData, ONLY: stderr
#endif
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                           SymMatSquare
!----------------------------------------------------------------------------

! Row ii of A*A is the sum of A(ii, kk) times row kk of A over the
! stored entries of row ii (Gustavson's method). The first pass counts
! the entries of each row of the product, the second pass computes them.
! marker(jj) .EQ. ii means column jj is already in row ii of the product.

MODULE PROCEDURE obj_SymMatSquare
INTEGER(I4B) :: n, ii, jj, kk, pp, qq, mm, cnt, nnz
INTEGER(I4B), ALLOCATABLE :: marker(:), pos(:), IA(:), JA(:)
REAL(DFP), ALLOCATABLE :: val(:)
REAL(DFP) :: aik

n = A%csr%nrow

#ifdef DEBUG_VER
IF (A%csr%ncol .NE. n) THEN
  CALL Errormsg( &
    msg="A is not square: nrow = "//ToString(n)// &
    ", ncol = "//ToString(A%csr%ncol)//"; obj is not changed.", &
    file=__FILE__, routine="obj_SymMatSquare()", line=__LINE__, &
    unitno=stderr)
  RETURN
END IF
#endif

ALLOCATE (marker(n), pos(n), IA(n + 1))
marker = 0

! symbolic pass: number of entries in each row of A*A
IA(1) = 1
DO ii = 1, n
  cnt = 0
  DO pp = A%csr%IA(ii), A%csr%IA(ii + 1) - 1
    kk = A%csr%JA(pp)
    DO qq = A%csr%IA(kk), A%csr%IA(kk + 1) - 1
      jj = A%csr%JA(qq)
      IF (marker(jj) .NE. ii) THEN
        marker(jj) = ii
        cnt = cnt + 1
      END IF
    END DO
  END DO
  IA(ii + 1) = IA(ii) + cnt
END DO

nnz = IA(n + 1) - 1
ALLOCATE (JA(nnz), val(nnz))
marker = 0

! numeric pass: column indices and values of A*A
DO ii = 1, n
  mm = IA(ii)
  DO pp = A%csr%IA(ii), A%csr%IA(ii + 1) - 1
    kk = A%csr%JA(pp)
    aik = A%A(pp)
    DO qq = A%csr%IA(kk), A%csr%IA(kk + 1) - 1
      jj = A%csr%JA(qq)
      IF (marker(jj) .NE. ii) THEN
        marker(jj) = ii
        pos(jj) = mm
        JA(mm) = jj
        val(mm) = aik * A%A(qq)
        mm = mm + 1
      ELSE
        val(pos(jj)) = val(pos(jj)) + aik * A%A(qq)
      END IF
    END DO
  END DO
END DO

! Initiate sorts the column indices of each row
CALL Initiate(obj=obj, A=val, IA=IA, JA=JA, &
              matrixProp=TRIM(A%matrixProp), ncol=n)

DEALLOCATE (marker, pos, IA, JA, val)
END PROCEDURE obj_SymMatSquare

END SUBMODULE Methods
