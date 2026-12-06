!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: GetValue gives zero for an entry that is not stored
!
! Description:
!   Regression test for issue #971. obj_Get2 used to leave VALUE
!   unchanged when the entry is not stored, so the old value of the
!   caller came back. The block version obj_Get10 had the same
!   problem. Now such an entry is zero.
!
!   The matrix is built from IA, JA and A. Entry (i, j) is 10 i + j.
!
!   | 11 12  .  . |
!   | 21 22 23  . |
!   |  . 32 33 34 |
!   |  .  . 43 44 |

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetValue
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat
INTEGER(I4B), PARAMETER :: IA(5) = [1, 3, 6, 9, 11]
INTEGER(I4B), PARAMETER :: JA(10) = [1, 2, 1, 2, 3, 2, 3, 4, 3, 4]
REAL(DFP), PARAMETER :: A(10) = REAL([11, 12, 21, 22, 23, 32, 33, 34, &
                                      43, 44], DFP)
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)

! Test 1: entry (1, 4) is not stored, so VALUE is zero
BLOCK
  REAL(DFP) :: VALUE

  VALUE = -1.0_DFP
  CALL GetValue(obj=mat, irow=1_I4B, icolumn=4_I4B, VALUE=VALUE)
  CALL OK(ABS(VALUE) .LT. tol, "GetValue: entry (1, 4) is zero")
END BLOCK

! Test 2: a stored entry still overwrites VALUE
BLOCK
  REAL(DFP) :: VALUE

  VALUE = -1.0_DFP
  CALL GetValue(obj=mat, irow=3_I4B, icolumn=4_I4B, VALUE=VALUE)
  CALL OK(ABS(VALUE - 34.0_DFP) .LT. tol, "GetValue: entry (3, 4)")
END BLOCK

! Test 3: a block with entries that are not stored
BLOCK
  REAL(DFP) :: VALUE(2, 2), expected(2, 2)
  INTEGER(I4B) :: nrow, ncol

  VALUE = -1.0_DFP
  CALL GetValue(obj=mat, irow=[1_I4B, 4_I4B], icolumn=[1_I4B, 4_I4B], &
                VALUE=VALUE, nrow=nrow, ncol=ncol)
  expected = RESHAPE([11.0_DFP, 0.0_DFP, 0.0_DFP, 44.0_DFP], [2, 2])
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetValue block: entries not stored are zero")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main
