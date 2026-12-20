!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Expand a lower triangular matrix to full CSR format

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: SSRToCSRBasic
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), ao(7)
INTEGER(I4B) :: ja(5), ia(4), jao(7), iao(4), indu(4), ierr

! The input is the lower triangle of
!   | 2 1 0 |
!   | 1 3 4 |
!   | 0 4 5 |
a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [1, 1, 2, 2, 3]
ia = [1, 2, 4, 6]

! Test 1: expand the matrix
CALL SSRToCSRBasic(3, a, ja, ia, 7, ao, jao, iao, indu, ierr)
CALL OK(ierr .EQ. 0, "success")
CALL OK(ALL(ABS(ao - &
            [2.0_DFP, 1.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 4.0_DFP, &
              5.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(jao .EQ. [1, 2, 1, 2, 3, 2, 3]), &
        "column indices")
CALL OK(ALL(iao .EQ. [1, 3, 6, 8]), &
        "row starts")

! Test 2: the result has 7 elements, but there is room for 5
CALL SSRToCSRBasic(3, a, ja, ia, 5, ao, jao, iao, indu, ierr)
CALL OK(ierr .EQ. 7, "arrays too small: needed size")

END PROGRAM main
