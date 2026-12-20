!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a CSR matrix to symmetric sparse skyline format

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRToSSS
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(7), diag(3), al(2), au(2)
INTEGER(I4B) :: ja(7), ia(4), jal(2), ial(4)

! The pattern of the matrix is symmetric, but the values are not
!   | 2 1 0 |
!   | 3 4 5 |
!   | 0 6 7 |
ia = [1, 3, 6, 8]

! Test 1: the columns are sorted
a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, 7.0_DFP]
ja = [1, 2, 1, 2, 3, 2, 3]
CALL CSRToSSS(3, a, ja, ia, .TRUE., diag, al, jal, ial, au)
CALL OK(ALL(ABS(diag - [2.0_DFP, 4.0_DFP, 7.0_DFP]) .LT. tol), &
        "diagonal")
CALL OK(ALL(ABS(al - [3.0_DFP, 6.0_DFP]) .LT. tol), &
        "lower triangle: values")
CALL OK(ALL(jal .EQ. [1, 2]), &
        "lower triangle: column indices")
CALL OK(ALL(ial .EQ. [1, 1, 2, 3]), &
        "lower triangle: row starts")
! au(k) is the mirror of al(k)
CALL OK(ALL(ABS(au - [1.0_DFP, 5.0_DFP]) .LT. tol), &
        "upper triangle: values")

! Test 2: row 2 is not sorted
a = [2.0_DFP, 1.0_DFP, 5.0_DFP, 3.0_DFP, 4.0_DFP, 6.0_DFP, 7.0_DFP]
ja = [1, 2, 3, 1, 2, 2, 3]
CALL CSRToSSS(3, a, ja, ia, .FALSE., diag, al, jal, ial, au)
CALL OK(ALL(ABS(diag - [2.0_DFP, 4.0_DFP, 7.0_DFP]) .LT. tol), &
        "not sorted: diagonal")
CALL OK(ALL(ABS(al - [3.0_DFP, 6.0_DFP]) .LT. tol), &
        "not sorted: lower triangle")
CALL OK(ALL(ABS(au - [1.0_DFP, 5.0_DFP]) .LT. tol), &
        "not sorted: upper triangle")

END PROGRAM main
