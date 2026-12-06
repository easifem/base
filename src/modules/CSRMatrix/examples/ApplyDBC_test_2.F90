!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: ApplyDBC on a row that does not store its diagonal entry
!
! Description:
!   The 3x3 matrix has IA = [1, 3, 4, 6] and JA = [1, 2, 1, 1, 3], so
!   row 2 does not store its diagonal entry (idiag(2) = 0). ApplyDBC
!   must not write A(0). Row 2 and column 2 become zero; row 2 gets no
!   one on the diagonal because the pattern has no place for it. In a
!   Debug build ApplyDBC prints an error message for row 2. The other
!   rows of dbcptrs get one on the diagonal as usual.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ApplyDBC
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: IA(4) = [1, 3, 4, 6]
INTEGER(I4B), PARAMETER :: JA(5) = [1, 2, 1, 1, 3]
REAL(DFP), PARAMETER :: A0(5) = REAL([1, 2, 3, 4, 5], DFP)
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: only the row without a diagonal entry
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP), PARAMETER :: expected(5) = REAL([1, 0, 0, 4, 5], DFP)
  CALL Initiate(obj=mat, A=A0, IA=IA, JA=JA)
  CALL ApplyDBC(obj=mat, dbcptrs=[2])
  CALL OK(mat%csr%idiag(2) .EQ. 0, "row 2 has no diagonal entry")
  CALL OK(MAXVAL(ABS(mat%A - expected)) .LT. tol, &
          "dbcptrs = [2]: row and column 2 are zero")
  CALL OK(ALL(mat%csr%JA .EQ. JA), "dbcptrs = [2]: pattern unchanged")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: a row with and a row without a diagonal entry
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP), PARAMETER :: expected(5) = REAL([1, 0, 0, 0, 5], DFP)
  CALL Initiate(obj=mat, A=A0, IA=IA, JA=JA)
  CALL ApplyDBC(obj=mat, dbcptrs=[1, 2])
  CALL OK(MAXVAL(ABS(mat%A - expected)) .LT. tol, &
          "dbcptrs = [1, 2]: diagonal of row 1 is one")
  CALL DEALLOCATE(mat)
END BLOCK

END PROGRAM main
