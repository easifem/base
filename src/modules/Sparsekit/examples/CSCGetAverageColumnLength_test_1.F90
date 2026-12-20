!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Compute the average length of the columns

PROGRAM main
USE GlobalData, ONLY: DFP
USE Sparsekit, ONLY: CSCGetAverageColumnLength
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: av, st

! Test 1: the columns have one and three elements
CALL CSCGetAverageColumnLength(2, [1, 2, 5], av, st)
CALL OK(ABS(av - 2.0_DFP) .LT. tol, "average")
CALL OK(ABS(st - 1.0_DFP) .LT. tol, "standard deviation")

! Test 2: all columns have two elements
CALL CSCGetAverageColumnLength(3, [1, 3, 5, 7], av, st)
CALL OK(ABS(av - 2.0_DFP) .LT. tol, "equal columns: average")
CALL OK(ABS(st) .LT. tol, "equal columns: standard deviation")

END PROGRAM main
