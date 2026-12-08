!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: ApplyDBC on a matrix with more columns than rows
!
! Description:
!   The 2x3 matrix has IA = [1, 3, 5] and JA = [1, 3, 2, 3], so column
!   3 is larger than nrow = 2. ApplyDBC must not read past the end of
!   its mask array. Row 1 and column 1 become zero, entry (1, 1) becomes
!   one, and the entries in column 3 keep their values except in row 1.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ApplyDBC
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SIZE
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: IA(3) = [1, 3, 5]
INTEGER(I4B), PARAMETER :: JA(4) = [1, 3, 2, 3]
REAL(DFP), PARAMETER :: A0(4) = REAL([1, 2, 3, 4], DFP)
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: dbcptrs = [1]
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP), PARAMETER :: expected(4) = REAL([1, 0, 3, 4], DFP)
  CALL Initiate(obj=mat, A=A0, IA=IA, JA=JA, ncol=3)
  CALL OK(SIZE(mat, 1) .EQ. 2 .AND. SIZE(mat, 2) .EQ. 3, &
          "matrix is 2x3")
  CALL ApplyDBC(obj=mat, dbcptrs=[1])
  CALL OK(MAXVAL(ABS(mat%A - expected)) .LT. tol, &
          "dbcptrs = [1]: row 1 zeroed, diagonal is one")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: dbcptrs = [2]
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP), PARAMETER :: expected(4) = REAL([1, 2, 1, 0], DFP)
  CALL Initiate(obj=mat, A=A0, IA=IA, JA=JA, ncol=3)
  CALL ApplyDBC(obj=mat, dbcptrs=[2])
  CALL OK(MAXVAL(ABS(mat%A - expected)) .LT. tol, &
          "dbcptrs = [2]: row 2 zeroed, column 3 kept")
  CALL DEALLOCATE(mat)
END BLOCK

END PROGRAM main
