!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: DiagSize is zero for negative sizes

PROGRAM main
USE DiagUtility, ONLY: DiagSize
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: negative number of rows
CALL OK(DiagSize(-2_I4B, 3_I4B, 0_I4B) .EQ. 0_I4B, "m = -2")

! Test 2: negative number of columns
CALL OK(DiagSize(3_I4B, -2_I4B, -1_I4B) .EQ. 0_I4B, "n = -2")

! Test 3: diagonals outside the matrix
CALL OK(DiagSize(3_I4B, 4_I4B, 5_I4B) .EQ. 0_I4B, "diagNo = 5")
CALL OK(DiagSize(3_I4B, 4_I4B, -4_I4B) .EQ. 0_I4B, "diagNo = -4")

END PROGRAM main
