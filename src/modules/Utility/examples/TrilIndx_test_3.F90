!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: TrilIndx with a diagNo far outside the matrix

PROGRAM main
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriagUtility, ONLY: TrilIndx

IMPLICIT NONE

INTEGER(I4B), PARAMETER :: big = HUGE(1_I4B)
INTEGER(I4B), PARAMETER :: small = -big - 1_I4B
INTEGER(I4B), ALLOCATABLE :: indx(:, :), all_indx(:, :)

! all 15 entries of a (3, 5) matrix, starting at the last super-diagonal
all_indx = TrilIndx(m=3_I4B, n=5_I4B, diagNo=4_I4B)
CALL OK(SIZE(all_indx, 1) .EQ. 15_I4B, "diagNo=4: size")

! Test 1: above the matrix, all entries in the same order
! The run takes very long if the routine visits each diagonal
indx = TrilIndx(m=3_I4B, n=5_I4B, diagNo=big)
CALL OK(SIZE(indx, 1) .EQ. 15_I4B, "diagNo=HUGE: size")
CALL OK(ALL(indx .EQ. all_indx), "diagNo=HUGE: all entries")

! Test 2: below the matrix, empty
indx = TrilIndx(m=3_I4B, n=5_I4B, diagNo=-big)
CALL OK(SIZE(indx, 1) .EQ. 0_I4B, "diagNo=-HUGE: empty")

indx = TrilIndx(m=3_I4B, n=5_I4B, diagNo=small)
CALL OK(SIZE(indx, 1) .EQ. 0_I4B, "diagNo=-HUGE-1: empty")

END PROGRAM main
