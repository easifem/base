!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Incomplete LU factorization with a level of fill

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: ILUK
USE Sparsekit, ONLY: LUSolve
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! A = | 2 1 1 |
!     | 4 4 0 |
!     | 2 0 5 |
! Without dropping, the factors are
!   L = | 1    0  0 |   U = | 2 1  1 |
!       | 2    1  0 |       | 0 2 -2 |
!       | 1 -1/2  1 |       | 0 0  3 |
! The last element of row 2 of U and of row 3 of L are fill of level 1
REAL(DFP) :: a(7), alu(10), w(3), x(3)
INTEGER(I4B) :: ja(7), ia(4), jlu(10), ju(3), levs(10), jw(9), ierr

a = [2.0_DFP, 1.0_DFP, 1.0_DFP, 4.0_DFP, 4.0_DFP, 2.0_DFP, 5.0_DFP]
ja = [1, 2, 3, 1, 2, 1, 3]
ia = [1, 4, 6, 8]

! Test 1: lfil = 1 gives the complete factors
CALL ILUK(3, a, ja, ia, 1, alu, jlu, ju, levs, 10, w, jw, ierr)
CALL OK(ierr .EQ. 0, "complete: success")
CALL OK(ALL(ABS(1.0_DFP/alu(1:3) - [2.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
        "complete: diagonal of U")
CALL OK(ALL(jlu(1:4) .EQ. [5, 7, 9, 11]), &
        "complete: row starts")
CALL OK(ALL(ju .EQ. [5, 8, 11]), &
        "complete: row starts of U")
CALL OK(ALL(jlu(5:10) .EQ. [2, 3, 1, 3, 1, 2]), &
        "complete: column indices")
CALL OK(ALL(ABS(alu(5:10) - &
            [1.0_DFP, 1.0_DFP, 2.0_DFP, -2.0_DFP, 1.0_DFP, &
              -0.5_DFP]) .LT. tol), &
        "complete: values")
CALL OK(ALL(levs([5, 6, 8]) .EQ. [0, 0, 1]), &
        "complete: levels of U")

! Test 2: solve A*x = b. The solution is (1, 2, 3).
CALL LUSolve(3, [7.0_DFP, 12.0_DFP, 17.0_DFP], x, alu, jlu, ju)
CALL OK(ALL(ABS(x - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
        "solution with the complete factors")

! Test 3: lfil = 0 keeps the pattern of A
CALL ILUK(3, a, ja, ia, 0, alu, jlu, ju, levs, 10, w, jw, ierr)
CALL OK(ierr .EQ. 0, "no fill: success")
CALL OK(ALL(ABS(1.0_DFP/alu(1:3) - [2.0_DFP, 2.0_DFP, 4.0_DFP]) .LT. tol), &
        "no fill: diagonal of U")
CALL OK(ALL(jlu(1:8) .EQ. [5, 7, 8, 9, 2, 3, 1, 1]), &
        "no fill: row starts and columns")
CALL OK(ALL(ju .EQ. [5, 8, 9]), &
        "no fill: row starts of U")
CALL OK(ALL(ABS(alu(5:8) - [1.0_DFP, 1.0_DFP, 2.0_DFP, 1.0_DFP]) .LT. tol), &
        "no fill: values")

! Test 4: errors
CALL ILUK(3, a, ja, ia, 1, alu, jlu, ju, levs, 6, w, jw, ierr)
CALL OK(ierr .EQ. -2, "no room for row 2 of L")
CALL ILUK(3, a, ja, ia, 1, alu, jlu, ju, levs, 5, w, jw, ierr)
CALL OK(ierr .EQ. -3, "no room for row 1 of U")
CALL ILUK(3, a, ja, ia, -1, alu, jlu, ju, levs, 10, w, jw, ierr)
CALL OK(ierr .EQ. -4, "negative lfil")
a(1) = 0.0_DFP
CALL ILUK(3, a, ja, ia, 0, alu, jlu, ju, levs, 10, w, jw, ierr)
CALL OK(ierr .EQ. -5, "zero pivot")

END PROGRAM main
