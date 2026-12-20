!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Incomplete LU factorization with a drop tolerance

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: ILUD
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
REAL(DFP) :: a(7), alu(10), w(6), x(3)
INTEGER(I4B) :: ja(7), ia(4), jlu(10), ju(3), jw(6), ierr

a = [2.0_DFP, 1.0_DFP, 1.0_DFP, 4.0_DFP, 4.0_DFP, 2.0_DFP, 5.0_DFP]
ja = [1, 2, 3, 1, 2, 1, 3]
ia = [1, 4, 6, 8]

! Test 1: a zero drop tolerance gives the complete factors
CALL ILUD(3, a, ja, ia, 0.0_DFP, 0.0_DFP, alu, jlu, ju, 10, w, jw, ierr)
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

! Test 2: solve A*x = b. The solution is (1, 2, 3).
CALL LUSolve(3, [7.0_DFP, 12.0_DFP, 17.0_DFP], x, alu, jlu, ju)
CALL OK(ALL(ABS(x - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
        "solution with the complete factors")

! Test 3: the drop tolerance 0.6 removes all elements of U
CALL ILUD(3, a, ja, ia, 0.0_DFP, 0.6_DFP, alu, jlu, ju, 10, w, jw, ierr)
CALL OK(ALL(ABS(1.0_DFP/alu(1:3) - [2.0_DFP, 4.0_DFP, 5.0_DFP]) .LT. tol), &
        "alph = 0: diagonal of U")
CALL OK(ALL(jlu(1:6) .EQ. [5, 5, 6, 7, 1, 1]), &
        "alph = 0: row starts and columns")
CALL OK(ALL(ABS(alu(5:6) - [2.0_DFP, 1.0_DFP]) .LT. tol), &
        "alph = 0: values of L")

! Test 4: alph = 1 adds the removed elements to the diagonal.
! The routine also removes row 3 of L. L*U has the same row sums as A.
CALL ILUD(3, a, ja, ia, 1.0_DFP, 0.6_DFP, alu, jlu, ju, 10, w, jw, ierr)
CALL OK(ALL(ABS(1.0_DFP/alu(1:3) - [4.0_DFP, 4.0_DFP, 7.0_DFP]) .LT. tol), &
        "alph = 1: diagonal of U")
CALL OK(ALL(jlu(1:5) .EQ. [5, 5, 6, 6, 1]), &
        "alph = 1: row starts and column")
CALL OK(ALL(ABS(alu(5:5) - [1.0_DFP]) .LT. tol), &
        "alph = 1: value of L")

! Test 5: errors
CALL ILUD(3, a, ja, ia, 0.0_DFP, 0.0_DFP, alu, jlu, ju, 9, w, jw, ierr)
CALL OK(ierr .EQ. -2, "arrays too small")
a(4:5) = 0.0_DFP
CALL ILUD(3, a, ja, ia, 0.0_DFP, 0.0_DFP, alu, jlu, ju, 10, w, jw, ierr)
CALL OK(ierr .EQ. -3, "zero row")

END PROGRAM main
