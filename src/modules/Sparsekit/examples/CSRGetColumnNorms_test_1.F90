!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find the norm of each column

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetColumnNorms
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(4), diag(3)
INTEGER(I4B) :: ja(4), ia(3)

! The rows of the matrix are (3, 0, 1) and (-4, 2, 0)
a = [3.0_DFP, 1.0_DFP, -4.0_DFP, 2.0_DFP]
ja = [1, 3, 1, 2]
ia = [1, 3, 5]

! Test 1: nrm = 0 selects the max-norm
CALL CSRGetColumnNorms(2, 0, a, ja, ia, diag)
CALL OK(ALL(ABS(diag - [4.0_DFP, 2.0_DFP, 1.0_DFP]) .LT. tol), &
        "max-norm")

! Test 2: nrm = 1 selects the 1-norm
CALL CSRGetColumnNorms(2, 1, a, ja, ia, diag)
CALL OK(ALL(ABS(diag - [7.0_DFP, 2.0_DFP, 1.0_DFP]) .LT. tol), &
        "1-norm")

! Test 3: nrm = 2 selects the 2-norm
CALL CSRGetColumnNorms(2, 2, a, ja, ia, diag)
CALL OK(ALL(ABS(diag - [5.0_DFP, 2.0_DFP, 1.0_DFP]) .LT. tol), &
        "2-norm")

END PROGRAM main
