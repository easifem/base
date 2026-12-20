!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a coordinate matrix to ELLPACK format

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: COOToELL
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), ao(3, 2)
INTEGER(I4B) :: ja(5), ia(5), jao(3, 2), nc, ierr

! The elements are not in order. The matrix is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |
a = [5.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP, 1.0_DFP]
ia = [3, 2, 1, 3, 1]
ja = [3, 2, 1, 1, 3]

! Test 1: the longest row has two elements
CALL COOToELL(1, 3, 5, a, ja, ia, ao, jao, 3, 2, nc, ierr)
CALL OK(ierr .EQ. 0 .AND. nc .EQ. 2, "success")
CALL OK(ALL(ABS(ao(1, :) - [2.0_DFP, 1.0_DFP]) .LT. tol), &
        "row 1: values")
CALL OK(ALL(jao(1, :) .EQ. [1, 3]), &
        "row 1: column indices")
! Row 2 is filled with a zero and the row number
CALL OK(ALL(ABS(ao(2, :) - [3.0_DFP, 0.0_DFP]) .LT. tol), &
        "row 2: values")
CALL OK(ALL(jao(2, :) .EQ. [2, 2]), &
        "row 2: column indices")
! Row 3 keeps the order of the input
CALL OK(ALL(ABS(ao(3, :) - [5.0_DFP, 4.0_DFP]) .LT. tol), &
        "row 3: values")
CALL OK(ALL(jao(3, :) .EQ. [3, 1]), &
        "row 3: column indices")

! Test 2: one column is not enough
CALL COOToELL(1, 3, 5, a, ja, ia, ao, jao, 3, 1, nc, ierr)
CALL OK(ierr .EQ. 2, "not enough columns: needed number")

END PROGRAM main
