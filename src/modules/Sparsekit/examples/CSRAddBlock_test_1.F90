!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Add a matrix to a block of another matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRAddBlock
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), b(3), c(7)
INTEGER(I4B) :: ja(5), ia(4), jb(3), ib(3), jc(7), ic(5), nrowc, ncolc, ierr

! The matrices A and B are
!   | 2 0 1 |    | 10 20 |
!   | 0 3 0 |    |  0 30 |
!   | 4 0 5 |
a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [1, 3, 2, 1, 3]
ia = [1, 3, 4, 6]
b = [10.0_DFP, 20.0_DFP, 30.0_DFP]
jb = [1, 2, 2]
ib = [1, 3, 4]

! Test 1: add B to the block that starts at A(2, 2)
!   | 2  0  1 |
!   | 0 13 20 |
!   | 4  0 35 |
CALL CSRAddBlock(3, 3, a, ja, ia, 2, 2, 1, 2, 2, b, jb, ib, nrowc, ncolc, &
                 c, jc, ic, 7, ierr)
CALL OK(ierr .EQ. 0, "block inside A: success")
CALL OK(nrowc .EQ. 3 .AND. ncolc .EQ. 3, "block inside A: size of C")
CALL OK(ALL(ABS(c(1:6) - &
            [2.0_DFP, 1.0_DFP, 13.0_DFP, 20.0_DFP, 4.0_DFP, &
              35.0_DFP]) .LT. tol), &
        "block inside A: values")
CALL OK(ALL(jc(1:6) .EQ. [1, 3, 2, 3, 1, 3]), &
        "block inside A: column indices")
CALL OK(ALL(ic(1:4) .EQ. [1, 3, 5, 7]), &
        "block inside A: row starts")

! Test 2: a block that starts at A(3, 3) does not fit, so C is larger than A
!   | 2 0  1  0 |
!   | 0 3  0  0 |
!   | 4 0 15 20 |
!   | 0 0  0 30 |
CALL CSRAddBlock(3, 3, a, ja, ia, 3, 3, 1, 2, 2, b, jb, ib, nrowc, ncolc, &
                 c, jc, ic, 7, ierr)
CALL OK(ierr .EQ. 0, "larger result: success")
CALL OK(nrowc .EQ. 4 .AND. ncolc .EQ. 4, "larger result: size of C")
CALL OK(ALL(ABS(c - &
            [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 15.0_DFP, 20.0_DFP, &
              30.0_DFP]) .LT. tol), &
        "larger result: values")
CALL OK(ALL(jc .EQ. [1, 3, 2, 1, 3, 4, 4]), &
        "larger result: column indices")
CALL OK(ALL(ic .EQ. [1, 3, 4, 7, 8]), &
        "larger result: row starts")

! Test 3: there is room for two elements only
CALL CSRAddBlock(3, 3, a, ja, ia, 2, 2, 1, 2, 2, b, jb, ib, nrowc, ncolc, &
                 c, jc, ic, 2, ierr)
CALL OK(ierr .EQ. 2, "arrays too small: stops in row 2")

END PROGRAM main
