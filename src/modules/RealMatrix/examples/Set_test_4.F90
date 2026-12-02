!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Set of the main diagonal of a rectangular RealMatrix_

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: MATRIX_DIAGONAL
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: Set
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a 3 x 2 matrix has a main diagonal of length 2
BLOCK
  TYPE(RealMatrix_) :: obj
  CALL Initiate(obj, [3_I4B, 2_I4B])
  CALL Set(obj, [1.0_DFP, 2.0_DFP, 9.0_DFP], 0_I4B, MATRIX_DIAGONAL)
  CALL OK(obj%val(1, 1) .EQ. 1.0_DFP .AND. obj%val(2, 2) .EQ. 2.0_DFP, &
          "Set4: diagonal of 3 x 2 matrix")
  CALL OK(SUM(obj%val) .EQ. 3.0_DFP, "Set4: only 2 entries are set")
END BLOCK

END PROGRAM main
