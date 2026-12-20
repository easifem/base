!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a symmetric CSR matrix to skyline format

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRToSSK
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(7), asky(6)
INTEGER(I4B) :: ja(7), ia(4), isky(4), ierr

! The symmetric matrix in the tests is
!   | 2 1 3 |
!   | 1 4 0 |
!   | 3 0 5 |
a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 1.0_DFP, 4.0_DFP, 3.0_DFP, 5.0_DFP]
ja = [1, 2, 3, 1, 2, 1, 3]
ia = [1, 4, 6, 8]

! Test 1: imod = 1, so `isky` holds the start of each row
CALL CSRToSSK(3, 1, a, ja, ia, asky, isky, 6, ierr)
CALL OK(ierr .EQ. 0, "success")
! Row 3 is (3, 0, 5). Its zero is stored too.
CALL OK(ALL(ABS(asky - &
            [2.0_DFP, 1.0_DFP, 4.0_DFP, 3.0_DFP, 0.0_DFP, &
              5.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(isky .EQ. [1, 2, 4, 7]), &
        "imod = 1: start of each row")

! Test 2: imod = 0, so `isky` holds the position before each row
CALL CSRToSSK(3, 0, a, ja, ia, asky, isky, 6, ierr)
CALL OK(ALL(isky(1:3) .EQ. [0, 1, 3]), &
        "imod = 0: position before each row")

! Test 3: imod = 2, so `isky` holds the end of each row
CALL CSRToSSK(3, 2, a, ja, ia, asky, isky, 6, ierr)
CALL OK(ALL(isky(1:3) .EQ. [1, 3, 6]), &
        "imod = 2: end of each row")

! Test 4: the result has 6 elements, but there is room for 5
CALL CSRToSSK(3, 1, a, ja, ia, asky, isky, 5, ierr)
CALL OK(ierr .EQ. 6, "array too small: needed size")

END PROGRAM main
