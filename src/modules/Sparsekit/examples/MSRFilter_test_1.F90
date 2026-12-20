!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Remove small elements from an MSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: MSRFilter
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), b(5)
INTEGER(I4B) :: ja(5), jb(5), ierr

! The rows of the matrix are (0.1, 3) and (-0.2, 5)
a = [0.1_DFP, 5.0_DFP, 0.0_DFP, 3.0_DFP, -0.2_DFP]
ja = [4, 5, 6, 2, 1]

! Test 1: the routine removes -0.2, but never a diagonal element
CALL MSRFilter(2, 1, 1.0_DFP, a, ja, b, jb, 5, ierr)
CALL OK(ierr .EQ. 0, "success")
CALL OK(ALL(ABS(b(1:2) - [0.1_DFP, 5.0_DFP]) .LT. tol), &
        "diagonal")
CALL OK(ALL(jb(1:3) .EQ. [4, 5, 5]), &
        "row starts")
CALL OK(ALL(ABS(b(4:4) - [3.0_DFP]) .LT. tol), &
        "other elements: value")
CALL OK(ALL(jb(4:4) .EQ. [2]), &
        "other elements: column index")

! Test 2: job = 3 compares with 0.01 times the largest magnitude of the row.
! The limits are 0.03 and 0.05, so all elements stay.
CALL MSRFilter(2, 3, 0.01_DFP, a, ja, b, jb, 5, ierr)
CALL OK(ALL(jb .EQ. [4, 5, 6, 2, 1]), &
        "job = 3: pointers and column indices")
CALL OK(ALL(ABS(b(4:5) - [3.0_DFP, -0.2_DFP]) .LT. tol), &
        "job = 3: other elements")

! Test 3: there is no room for the first off-diagonal element
CALL MSRFilter(2, 1, 1.0_DFP, a, ja, b, jb, 3, ierr)
CALL OK(ierr .EQ. 1, "arrays too small: stops in row 1")

END PROGRAM main
