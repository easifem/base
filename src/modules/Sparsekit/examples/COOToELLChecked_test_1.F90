!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a coordinate matrix to ELLPACK format with checks

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: COOToELLChecked
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), ac(3, 2)
INTEGER(I4B) :: ja(5), ia(5), jac(3, 2), ncmax, ierr

! The matrix in the first two tests is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |
a = [5.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP, 1.0_DFP]
ia = [3, 2, 1, 3, 1]
ja = [3, 2, 1, 1, 3]

! Test 1: the longest row has two elements
CALL COOToELLChecked(3, 5, a, ja, ia, ac, jac, 3, 2, ncmax, ierr)
CALL OK(ierr .EQ. 0 .AND. ncmax .EQ. 2, "success")
CALL OK(ALL(ABS(ac(1, :) - [2.0_DFP, 1.0_DFP]) .LT. tol), &
        "row 1: values")
CALL OK(ALL(jac(1, :) .EQ. [1, 3]), &
        "row 1: column indices")
! Row 2 is filled with a zero and the column n = 3
CALL OK(ALL(ABS(ac(2, :) - [3.0_DFP, 0.0_DFP]) .LT. tol), &
        "row 2: values")
CALL OK(ALL(jac(2, :) .EQ. [2, 3]), &
        "row 2: column indices")
CALL OK(ALL(ABS(ac(3, :) - [5.0_DFP, 4.0_DFP]) .LT. tol), &
        "row 3: values")
CALL OK(ALL(jac(3, :) .EQ. [3, 1]), &
        "row 3: column indices")

! Test 2: one column is not enough
CALL COOToELLChecked(3, 5, a, ja, ia, ac, jac, 3, 1, ncmax, ierr)
CALL OK(ierr .EQ. -1 .AND. ncmax .EQ. 2, "not enough columns")

! Test 3: row 2 has no elements, so the routine gives a warning
a(1:2) = [1.0_DFP, 2.0_DFP]
ia(1:2) = [1, 3]
ja(1:2) = [1, 3]
CALL COOToELLChecked(3, 2, a, ja, ia, ac, jac, 3, 2, ncmax, ierr)
CALL OK(ierr .EQ. 2, "warning for an empty row")

END PROGRAM main
