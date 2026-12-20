!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Scale the rows of a CSR matrix in place

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRDivideRows
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(4), diag(2)
INTEGER(I4B) :: ja(4), ia(3)

ja = [1, 2, 1, 2]
ia = [1, 3, 5]

! Test 1: job = 0 divides row 1 by 2 and row 2 by 4
a = [2.0_DFP, 4.0_DFP, 8.0_DFP, 4.0_DFP]
diag = [2.0_DFP, 4.0_DFP]
CALL CSRDivideRows(2, a, ja, ia, diag, 0)
CALL OK(ALL(ABS(a - [1.0_DFP, 2.0_DFP, 2.0_DFP, 1.0_DFP]) .LT. tol), &
        "job = 0: values")
CALL OK(ALL(ABS(diag - [0.5_DFP, 0.25_DFP]) .LT. tol), &
        "job = 0: factor of each row")

! Test 2: the divisor of row 2 is zero, so this row stays the same
a = [2.0_DFP, 4.0_DFP, 8.0_DFP, 4.0_DFP]
diag = [2.0_DFP, 0.0_DFP]
CALL CSRDivideRows(2, a, ja, ia, diag, 0)
CALL OK(ALL(ABS(a - [1.0_DFP, 2.0_DFP, 8.0_DFP, 4.0_DFP]) .LT. tol), &
        "zero divisor: values")
CALL OK(ALL(ABS(diag - [0.5_DFP, 1.0_DFP]) .LT. tol), &
        "zero divisor: factor of each row")

! Test 3: job = 1 divides by the largest magnitude. The divisor of row 1 is
! -4, because its diagonal element is negative.
a = [-2.0_DFP, 4.0_DFP, 5.0_DFP, 10.0_DFP]
CALL CSRDivideRows(2, a, ja, ia, diag, 1)
CALL OK(ALL(ABS(a - [0.5_DFP, -1.0_DFP, 0.5_DFP, 1.0_DFP]) .LT. tol), &
        "job = 1: values")
CALL OK(ALL(ABS(diag - [-0.25_DFP, 0.1_DFP]) .LT. tol), &
        "job = 1: factor of each row")

! Test 4: job = 2 divides by the 2-norm. The norms are 5 and 10.
a = [3.0_DFP, 4.0_DFP, 6.0_DFP, 8.0_DFP]
CALL CSRDivideRows(2, a, ja, ia, diag, 2)
CALL OK(ALL(ABS(a - [0.6_DFP, 0.8_DFP, 0.6_DFP, 0.8_DFP]) .LT. tol), &
        "job = 2: values")
CALL OK(ALL(ABS(diag - [0.2_DFP, 0.1_DFP]) .LT. tol), &
        "job = 2: factor of each row")

END PROGRAM main
