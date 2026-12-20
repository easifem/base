!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find the norm of each row

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetRowNorms
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(3), diag(2)
INTEGER(I4B) :: ia(3)

! The rows of the matrix are (3, -4) and (0, 2).
! The routine does not need the column indices.
a = [3.0_DFP, -4.0_DFP, 2.0_DFP]
ia = [1, 3, 4]

! Test 1: nrm = 0 selects the max-norm
CALL CSRGetRowNorms(2, 0, a, ia, diag)
CALL OK(ALL(ABS(diag - [4.0_DFP, 2.0_DFP]) .LT. tol), &
        "max-norm")

! Test 2: nrm = 1 selects the 1-norm
CALL CSRGetRowNorms(2, 1, a, ia, diag)
CALL OK(ALL(ABS(diag - [7.0_DFP, 2.0_DFP]) .LT. tol), &
        "1-norm")

! Test 3: nrm = 2 selects the 2-norm
CALL CSRGetRowNorms(2, 2, a, ia, diag)
CALL OK(ALL(ABS(diag - [5.0_DFP, 2.0_DFP]) .LT. tol), &
        "2-norm")

END PROGRAM main
