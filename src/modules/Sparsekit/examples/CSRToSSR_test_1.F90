!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Extract the lower triangle of a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRToSSR
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The symmetric matrix in the tests is
!   | 2 1 0 |
!   | 1 3 4 |
!   | 0 4 5 |
REAL(DFP) :: a(7), ao(5)
INTEGER(I4B) :: ja(7), ia(4), jao(5), iao(4), ierr

ia = [1, 3, 6, 8]

! Test 1: columns in increasing order
a = [2.0_DFP, 1.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [1, 2, 1, 2, 3, 2, 3]
CALL CSRToSSR(3, a, ja, ia, 5, ao, jao, iao, ierr)
CALL OK(ierr .EQ. 0, "success")
CALL OK(ALL(ABS(ao - &
            [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(jao .EQ. [1, 1, 2, 2, 3]), &
        "column indices")
CALL OK(ALL(iao .EQ. [1, 2, 4, 6]), &
        "row starts")

! Test 2: rows 2 and 3 start with the diagonal. It becomes the last element.
a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 1.0_DFP, 4.0_DFP, 5.0_DFP, 4.0_DFP]
ja = [1, 2, 2, 1, 3, 3, 2]
CALL CSRToSSR(3, a, ja, ia, 5, ao, jao, iao, ierr)
CALL OK(ALL(ABS(ao - &
            [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]) .LT. tol), &
        "diagonal first: values")
CALL OK(ALL(jao .EQ. [1, 1, 2, 2, 3]), &
        "diagonal first: column indices")

! Test 3: there is room for two elements only
CALL CSRToSSR(3, a, ja, ia, 2, ao, jao, iao, ierr)
CALL OK(ierr .EQ. 2, "arrays too small: stops in row 2")

END PROGRAM main
