!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Set of one diagonal, row or column of a square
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

! Test 1: main diagonal
BLOCK
  CALL Initiate(obj, [3_I4B, 3_I4B])
  CALL Set(obj, [1.0_DFP, 2.0_DFP, 3.0_DFP], 0_I4B, MATRIX_DIAGONAL)
  CALL OK(obj%val(1, 1) .EQ. 1.0_DFP .AND. obj%val(2, 2) .EQ. 2.0_DFP &
          .AND. obj%val(3, 3) .EQ. 3.0_DFP, "Set4: main diagonal")
  CALL OK(SUM(obj%val) .EQ. 6.0_DFP, "Set4: off-diagonal unchanged")
END BLOCK

! Test 2: first super-diagonal and first sub-diagonal
BLOCK
  CALL Initiate(obj, [3_I4B, 3_I4B])
  CALL Set(obj, [1.0_DFP, 2.0_DFP], 1_I4B, MATRIX_DIAGONAL)
  CALL Set(obj, [3.0_DFP, 4.0_DFP], -1_I4B, MATRIX_DIAGONAL)
  CALL OK(obj%val(1, 2) .EQ. 1.0_DFP .AND. obj%val(2, 3) .EQ. 2.0_DFP, &
          "Set4: super-diagonal")
  CALL OK(obj%val(2, 1) .EQ. 3.0_DFP .AND. obj%val(3, 2) .EQ. 4.0_DFP, &
          "Set4: sub-diagonal")
END BLOCK

! Test 3: a row and a column
BLOCK
  CALL Initiate(obj, [3_I4B, 3_I4B])
  CALL Set(obj, [1.0_DFP, 2.0_DFP, 3.0_DFP], 2_I4B, MATRIX_ROW)
  CALL OK(ALL(obj%val(2, :) .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP]), &
          "Set4: row 2")
  CALL Initiate(obj, [3_I4B, 3_I4B])
  CALL Set(obj, [4.0_DFP, 5.0_DFP, 6.0_DFP], 3_I4B, MATRIX_COLUMN)
  CALL OK(ALL(obj%val(:, 3) .EQ. [4.0_DFP, 5.0_DFP, 6.0_DFP]), &
          "Set4: column 3")
END BLOCK

END PROGRAM main
