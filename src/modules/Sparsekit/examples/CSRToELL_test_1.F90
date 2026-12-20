!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a CSR matrix to ELLPACK format

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRToELL
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The matrix in the tests is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |
REAL(DFP) :: a(5), coef(3, 2)
INTEGER(I4B) :: ja(5), ia(4), jcoef(3, 2), ndiag, ierr

a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [1, 3, 2, 1, 3]
ia = [1, 3, 4, 6]

! Test 1: the longest row has two elements
CALL CSRToELL(3, a, ja, ia, 2, coef, jcoef, 3, ndiag, ierr)
CALL OK(ierr .EQ. 0 .AND. ndiag .EQ. 2, "success")
CALL OK(ALL(ABS(coef(1, :) - [2.0_DFP, 1.0_DFP]) .LT. tol), &
        "row 1: values")
CALL OK(ALL(jcoef(1, :) .EQ. [1, 3]), &
        "row 1: column indices")
! Row 2 is filled with a zero and the row number
CALL OK(ALL(ABS(coef(2, :) - [3.0_DFP, 0.0_DFP]) .LT. tol), &
        "row 2: values")
CALL OK(ALL(jcoef(2, :) .EQ. [2, 2]), &
        "row 2: column indices")
CALL OK(ALL(ABS(coef(3, :) - [4.0_DFP, 5.0_DFP]) .LT. tol), &
        "row 3: values")
CALL OK(ALL(jcoef(3, :) .EQ. [1, 3]), &
        "row 3: column indices")

! Test 2: one column is not enough
CALL CSRToELL(3, a, ja, ia, 1, coef, jcoef, 3, ndiag, ierr)
CALL OK(ierr .EQ. 1, "not enough columns")

END PROGRAM main
