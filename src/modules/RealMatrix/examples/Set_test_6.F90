!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing Set of several diagonals of a rectangular RealMatrix_

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: MATRIX_DIAGONAL
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: Set
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a 2 x 3 matrix, main diagonal (length 2) and first
! sub-diagonal (length 1)
BLOCK
  TYPE(RealMatrix_) :: obj
  REAL(DFP) :: val(3, 2)
  CALL Initiate(obj, [2_I4B, 3_I4B])
  val(:, 1) = [1.0_DFP, 2.0_DFP, 9.0_DFP]
  val(:, 2) = [4.0_DFP, 9.0_DFP, 9.0_DFP]
  CALL Set(obj, val, [0_I4B, -1_I4B], MATRIX_DIAGONAL)
  CALL OK(obj%val(1, 1) .EQ. 1.0_DFP .AND. obj%val(2, 2) .EQ. 2.0_DFP, &
          "Set5: main diagonal of 2 x 3 matrix")
  CALL OK(obj%val(2, 1) .EQ. 4.0_DFP, "Set5: sub-diagonal of 2 x 3")
  CALL OK(SUM(obj%val) .EQ. 7.0_DFP, "Set5: only 3 entries are set")
END BLOCK

! Test 2: a 3 x 2 matrix, main diagonal (length 2) and first
! super-diagonal (length 1)
BLOCK
  TYPE(RealMatrix_) :: obj
  REAL(DFP) :: val(3, 2)
  CALL Initiate(obj, [3_I4B, 2_I4B])
  val(:, 1) = [1.0_DFP, 2.0_DFP, 9.0_DFP]
  val(:, 2) = [4.0_DFP, 9.0_DFP, 9.0_DFP]
  CALL Set(obj, val, [0_I4B, 1_I4B], MATRIX_DIAGONAL)
  CALL OK(obj%val(1, 2) .EQ. 4.0_DFP, "Set5: super-diagonal of 3 x 2")
  CALL OK(SUM(obj%val) .EQ. 7.0_DFP, "Set5: 3 x 2, only 3 entries")
END BLOCK

END PROGRAM main
