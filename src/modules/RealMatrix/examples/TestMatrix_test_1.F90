!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing TestMatrix, which returns a sample matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: TestMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: matrix number 1 is a 4 x 4 matrix with known columns
BLOCK
  REAL(DFP), ALLOCATABLE :: a(:, :)
  a = TestMatrix(1_I4B)
  CALL OK(ALL(SHAPE(a) .EQ. [4, 4]), "TestMatrix: shape of matrix 1")
  CALL OK(ALL(a(:, 1) .EQ. [3.0_DFP, -3.0_DFP, 6.0_DFP, -9.0_DFP]), &
          "TestMatrix: column 1")
  CALL OK(ALL(a(:, 4) .EQ. [2.0_DFP, 0.0_DFP, -5.0_DFP, 12.0_DFP]), &
          "TestMatrix: column 4")
END BLOCK

END PROGRAM main
