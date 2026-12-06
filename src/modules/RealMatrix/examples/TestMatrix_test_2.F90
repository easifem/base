!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: TestMatrix returns a 0 by 0 matrix for an unknown matNo

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: TestMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: matrix number 2 does not exist; the result is 0 x 0
BLOCK
  REAL(DFP), ALLOCATABLE :: a(:, :)
  a = TestMatrix(2_I4B)
  CALL OK(ALLOCATED(a), "TestMatrix: result allocated for matNo 2")
  IF (ALLOCATED(a)) THEN
    CALL OK(ALL(SHAPE(a) .EQ. [0, 0]), "TestMatrix: shape 0 x 0")
  ELSE
    CALL OK(.FALSE., "TestMatrix: shape 0 x 0")
  END IF
END BLOCK

END PROGRAM main
