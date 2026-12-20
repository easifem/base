!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert an ELLPACK matrix to a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: ELLToCSR
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), coef(3, 2)
INTEGER(I4B) :: ja(5), ia(4), jcoef(3, 2), ierr

! Row 2 has one element and a zero that fills the row
coef(1, :) = [2.0_DFP, 1.0_DFP]
coef(2, :) = [3.0_DFP, 0.0_DFP]
coef(3, :) = [4.0_DFP, 5.0_DFP]
jcoef(1, :) = [1, 3]
jcoef(2, :) = [2, 2]
jcoef(3, :) = [1, 3]

! Test 1: the routine drops the zero
CALL ELLToCSR(3, coef, jcoef, 3, 2, a, ja, ia, 5, ierr)
CALL OK(ierr .EQ. 0, "success")
CALL OK(ALL(ABS(a - &
            [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(ja .EQ. [1, 3, 2, 1, 3]), &
        "column indices")
CALL OK(ALL(ia .EQ. [1, 3, 4, 6]), &
        "row starts")

! Test 2: there is room for two elements only
CALL ELLToCSR(3, coef, jcoef, 3, 2, a, ja, ia, 2, ierr)
CALL OK(ierr .EQ. 3, "arrays too small")

END PROGRAM main
