!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Transpose a CSR matrix in place

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRTransposeInPlace
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The rows of the matrix in the tests are (1, 0, 2) and (0, -3, 0)
REAL(DFP) :: a(3)
INTEGER(I4B) :: ja(3), ia(6), iwk(3), ncol, ierr

! Test 1: the result has three rows
a = [1.0_DFP, 2.0_DFP, -3.0_DFP]
ja = [1, 3, 2]
ia(1:3) = [1, 3, 4]
ncol = 3
CALL CSRTransposeInPlace(2, ncol, a, ja, ia, iwk, ierr)
CALL OK(ierr .EQ. 0 .AND. ncol .EQ. 3, "success")
CALL OK(ALL(ABS(a - [1.0_DFP, -3.0_DFP, 2.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(ja .EQ. [1, 2, 1]), &
        "column indices")
CALL OK(ALL(ia(1:4) .EQ. [1, 2, 3, 4]), &
        "row starts")

! Test 2: with ncol = 5 the last two columns are empty
a = [1.0_DFP, 2.0_DFP, -3.0_DFP]
ja = [1, 3, 2]
ia(1:3) = [1, 3, 4]
ncol = 5
CALL CSRTransposeInPlace(2, ncol, a, ja, ia, iwk, ierr)
CALL OK(ierr .EQ. 0 .AND. ncol .EQ. 3, &
        "ncol is the last column with an element")

! Test 3: with ncol = 2 the column index 3 is too large
a = [1.0_DFP, 2.0_DFP, -3.0_DFP]
ja = [1, 3, 2]
ia(1:3) = [1, 3, 4]
ncol = 2
CALL CSRTransposeInPlace(2, ncol, a, ja, ia, iwk, ierr)
CALL OK(ierr .EQ. 3, "ncol too small: largest column index")
CALL OK(ALL(ja .EQ. [1, 3, 2]), &
        "ncol too small: the matrix does not change")

END PROGRAM main
