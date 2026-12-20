!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Scale the columns of a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRScaleColumns
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! A = | 1 2 0 |
!     | 0 3 4 |
REAL(DFP) :: a(4), b(4), diag(3)
INTEGER(I4B) :: ja(4), ia(3), jb(4), ib(3)

a = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
ja = [1, 2, 2, 3]
ia = [1, 3, 5]
! One factor for each column
diag = [2.0_DFP, 3.0_DFP, 10.0_DFP]

! Test 1: job = 1 computes the values and copies the structure
CALL CSRScaleColumns(2, 1, a, ja, ia, diag, b, jb, ib)
CALL OK(ALL(ABS(b - [2.0_DFP, 6.0_DFP, 9.0_DFP, 40.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(jb .EQ. [1, 2, 2, 3]), &
        "column indices")
CALL OK(ALL(ib .EQ. [1, 3, 5]), &
        "row starts")

! Test 2: job = 0 computes only the values
b = 0.0_DFP
jb = 0
ib = 0
CALL CSRScaleColumns(2, 0, a, ja, ia, diag, b, jb, ib)
CALL OK(ALL(ABS(b - [2.0_DFP, 6.0_DFP, 9.0_DFP, 40.0_DFP]) .LT. tol), &
        "job = 0: values")
CALL OK(ALL(jb .EQ. 0) .AND. ALL(ib .EQ. 0), "job = 0: no structure")

END PROGRAM main
