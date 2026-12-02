!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetValue by global row and column index: one entry, and a
! block of entries
!
! Description:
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

! Test 1: one entry by row and column index
BLOCK
  REAL(DFP) :: VALUE

  VALUE = 0.0_DFP
  CALL GetValue(obj=mat, irow=2_I4B, icolumn=3_I4B, VALUE=VALUE)
  CALL OK(ABS(VALUE - 23.0_DFP) .LT. tol, "GetValue: entry (2, 3)")

  CALL GetValue(obj=mat, irow=4_I4B, icolumn=4_I4B, VALUE=VALUE)
  CALL OK(ABS(VALUE - 44.0_DFP) .LT. tol, "GetValue: entry (4, 4)")
END BLOCK

! Test 2: a block of entries; VALUE may be larger than the block
BLOCK
  REAL(DFP) :: VALUE(3, 3), expected(2, 2)
  INTEGER(I4B) :: nrow, ncol

  VALUE = 0.0_DFP
  CALL GetValue(obj=mat, irow=[2_I4B, 3_I4B], icolumn=[2_I4B, 3_I4B], &
                VALUE=VALUE, nrow=nrow, ncol=ncol)
  expected = RESHAPE([22.0_DFP, 32.0_DFP, 23.0_DFP, 33.0_DFP], [2, 2])
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "GetValue block: nrow, ncol")
  CALL OK(ALL(ABS(VALUE(1:2, 1:2) - expected) .LT. tol), &
          "GetValue block: rows [2, 3], columns [2, 3]")
END BLOCK

! Test 3: rows and columns need not be sorted or of the same size
BLOCK
  REAL(DFP) :: VALUE(2, 1)
  INTEGER(I4B) :: nrow, ncol

  VALUE = 0.0_DFP
  CALL GetValue(obj=mat, irow=[3_I4B, 2_I4B], icolumn=[2_I4B], &
                VALUE=VALUE, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 1, "GetValue 2 by 1: nrow, ncol")
  CALL OK(ALL(ABS(VALUE(:, 1) - [32.0_DFP, 22.0_DFP]) .LT. tol), &
          "GetValue 2 by 1: rows [3, 2], column 2")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main
