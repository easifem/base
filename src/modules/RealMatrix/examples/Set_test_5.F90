!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Set of several diagonals, rows or columns of
! RealMatrix_

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: MATRIX_COLUMN
USE GlobalData, ONLY: MATRIX_DIAGONAL
USE GlobalData, ONLY: MATRIX_ROW
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: Set
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealMatrix_) :: obj

! Test 1: column j of val goes to diagonal indx(j)
BLOCK
  REAL(DFP) :: val(3, 2)
  CALL Initiate(obj, [3_I4B, 3_I4B])
  val(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  val(:, 2) = [7.0_DFP, 8.0_DFP, 0.0_DFP]
  CALL Set(obj, val, [0_I4B, -1_I4B], MATRIX_DIAGONAL)
  CALL OK(obj%val(1, 1) .EQ. 1.0_DFP .AND. obj%val(3, 3) .EQ. 3.0_DFP, &
          "Set5: main diagonal")
  CALL OK(obj%val(2, 1) .EQ. 7.0_DFP .AND. obj%val(3, 2) .EQ. 8.0_DFP, &
          "Set5: sub-diagonal")
END BLOCK

! Test 2: row j of val goes to row indx(j)
BLOCK
  REAL(DFP) :: val(2, 3)
  CALL Initiate(obj, [3_I4B, 3_I4B])
  val(1, :) = 1.0_DFP
  val(2, :) = 3.0_DFP
  CALL Set(obj, val, [1_I4B, 3_I4B], MATRIX_ROW)
  CALL OK(ALL(obj%val(1, :) .EQ. 1.0_DFP) .AND. &
          ALL(obj%val(3, :) .EQ. 3.0_DFP) .AND. &
          ALL(obj%val(2, :) .EQ. 0.0_DFP), "Set5: rows")
END BLOCK

! Test 3: column j of val goes to column indx(j)
BLOCK
  REAL(DFP) :: val(3, 2)
  CALL Initiate(obj, [3_I4B, 3_I4B])
  val(:, 1) = 2.0_DFP
  val(:, 2) = 5.0_DFP
  CALL Set(obj, val, [2_I4B, 1_I4B], MATRIX_COLUMN)
  CALL OK(ALL(obj%val(:, 2) .EQ. 2.0_DFP) .AND. &
          ALL(obj%val(:, 1) .EQ. 5.0_DFP) .AND. &
          ALL(obj%val(:, 3) .EQ. 0.0_DFP), "Set5: columns")
END BLOCK

END PROGRAM main
