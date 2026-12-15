!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: TriuIndx with a diagNo far outside the matrix

PROGRAM main
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriagUtility, ONLY: TriuIndx

IMPLICIT NONE

INTEGER(I4B), PARAMETER :: big = HUGE(1_I4B)
INTEGER(I4B), PARAMETER :: small = -big - 1_I4B
INTEGER(I4B), ALLOCATABLE :: indx(:, :), all_indx(:, :)

! all 15 entries of a (3, 5) matrix, starting at the last sub-diagonal
all_indx = TriuIndx(m=3_I4B, n=5_I4B, diagNo=-2_I4B)
CALL OK(SIZE(all_indx, 1) .EQ. 15_I4B, "diagNo=-2: size")

! Test 1: below the matrix, all entries in the same order
! The run takes very long if the routine visits each diagonal
indx = TriuIndx(m=3_I4B, n=5_I4B, diagNo=-big)
CALL OK(SIZE(indx, 1) .EQ. 15_I4B, "diagNo=-HUGE: size")
CALL OK(ALL(indx .EQ. all_indx), "diagNo=-HUGE: all entries")

indx = TriuIndx(m=3_I4B, n=5_I4B, diagNo=small)
CALL OK(SIZE(indx, 1) .EQ. 15_I4B, "diagNo=-HUGE-1: size")
CALL OK(ALL(indx .EQ. all_indx), "diagNo=-HUGE-1: all entries")

! Test 2: above the matrix, empty
indx = TriuIndx(m=3_I4B, n=5_I4B, diagNo=big)
CALL OK(SIZE(indx, 1) .EQ. 0_I4B, "diagNo=HUGE: empty")

END PROGRAM main
