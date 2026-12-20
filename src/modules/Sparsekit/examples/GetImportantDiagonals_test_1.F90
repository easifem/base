!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find the most important diagonals

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: GetImportantDiagonals
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The seven diagonals of a matrix with four rows have 10 elements
REAL(DFP) :: dcount(7)
INTEGER(I4B) :: dist(7), ioff(7), ndiag

! Test 1: diagonals with at least 20 percent of the elements
dist = [0, 1, 2, 4, 2, 1, 0]
CALL GetImportantDiagonals(4, 10, dist, 20, ndiag, ioff, dcount)
CALL OK(ndiag .EQ. 3, "number of diagonals")
CALL OK(ALL(ioff(1:3) .EQ. [0, 1, -1]), &
        "offsets")
CALL OK(ALL(ABS(dcount(1:3) - [40.0_DFP, 60.0_DFP, 80.0_DFP]) .LT. tol), &
        "accumulated percentages")
CALL OK(ALL(dist .EQ. [0, 1, -2, -4, -2, 1, 0]), &
        "negative values for the selected diagonals")

! Test 2: without a limit, the routine skips only the empty diagonals
dist = [0, 1, 2, 4, 2, 1, 0]
CALL GetImportantDiagonals(4, 10, dist, 0, ndiag, ioff, dcount)
CALL OK(ndiag .EQ. 5, "no limit: number of diagonals")
CALL OK(ABS(dcount(5) - 100.0_DFP) .LT. tol, "no limit: all elements")

END PROGRAM main
