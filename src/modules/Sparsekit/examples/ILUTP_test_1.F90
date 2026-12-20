!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: ILUT factorization with column pivoting

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: ILUTP
USE Sparsekit, ONLY: LUSolve
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! A = | 1 4 |
!     | 2 2 |
REAL(DFP) :: a(4), alu(5), w(3), x(2), y(2)
INTEGER(I4B) :: ja(4), ia(3), jlu(5), ju(2), jw(4), iperm(4), k, ierr

a = [1.0_DFP, 4.0_DFP, 2.0_DFP, 2.0_DFP]
ja = [1, 2, 1, 2]
ia = [1, 3, 5]

! Test 1: 4*permtol is larger than 1, so columns 1 and 2 change places.
! L = | 1   0 |   U = | 4  1  |
!     | 1/2 1 |       | 0 3/2 |
CALL ILUTP(2, a, ja, ia, 2, 0.0_DFP, 0.5_DFP, 2, alu, jlu, ju, 5, w, jw, &
  iperm, ierr)
CALL OK(ierr .EQ. 0, "swap: success")
CALL OK(ALL(iperm .EQ. [2, 1, 2, 1]), &
        "swap: permutation")
CALL OK(ALL(ja .EQ. [2, 1, 2, 1]), &
        "swap: new column numbers")
CALL OK(ALL(ABS(1.0_DFP/alu(1:2) - [4.0_DFP, 1.5_DFP]) .LT. tol), &
        "swap: diagonal of U")
CALL OK(ALL(jlu .EQ. [4, 5, 6, 2, 1]), &
        "swap: row starts and columns")
CALL OK(ALL(ABS(alu(4:5) - [1.0_DFP, 0.5_DFP]) .LT. tol), &
        "swap: values")

! Test 2: solve A*x = b. The solution is (1, 2).
! LUSolve gives the unknowns in the new order.
CALL LUSolve(2, [9.0_DFP, 6.0_DFP], y, alu, jlu, ju)
x(iperm(1:2)) = y
CALL OK(ALL(ABS(y - [2.0_DFP, 1.0_DFP]) .LT. tol), &
        "solution in the new order")
CALL OK(ALL(ABS(x - [1.0_DFP, 2.0_DFP]) .LT. tol), &
        "solution in the old order")

! Test 3: restore the column numbers
DO k = ia(1), ia(3) - 1
  ja(k) = iperm(ja(k))
END DO
CALL OK(ALL(ja .EQ. [1, 2, 1, 2]), &
        "old column numbers")

! Test 4: permtol = 0 allows no swap
CALL ILUTP(2, a, ja, ia, 2, 0.0_DFP, 0.0_DFP, 2, alu, jlu, ju, 5, w, jw, &
  iperm, ierr)
CALL OK(ALL(iperm .EQ. [1, 2, 1, 2]), &
        "permtol = 0: permutation")
CALL OK(ALL(ABS(1.0_DFP/alu(1:2) - [1.0_DFP, -6.0_DFP]) .LT. tol), &
        "permtol = 0: diagonal of U")

! Test 5: the swap must stay inside a block of size 1
CALL ILUTP(2, a, ja, ia, 2, 0.0_DFP, 0.5_DFP, 1, alu, jlu, ju, 5, w, jw, &
  iperm, ierr)
CALL OK(ALL(iperm .EQ. [1, 2, 1, 2]), &
        "mbloc = 1: permutation")

! Test 6: errors
CALL ILUTP(2, a, ja, ia, 2, 0.0_DFP, 0.5_DFP, 2, alu, jlu, ju, 4, w, jw, &
  iperm, ierr)
CALL OK(ierr .EQ. -2, "no room for row 2 of L")
CALL ILUTP(2, a, ja, ia, 2, 0.0_DFP, 0.5_DFP, 2, alu, jlu, ju, 3, w, jw, &
  iperm, ierr)
CALL OK(ierr .EQ. -3, "no room for row 1 of U")
CALL ILUTP(2, a, ja, ia, -1, 0.0_DFP, 0.5_DFP, 2, alu, jlu, ju, 5, w, jw, &
  iperm, ierr)
CALL OK(ierr .EQ. -4, "negative lfil")
a(1:2) = 0.0_DFP
CALL ILUTP(2, a, ja, ia, 2, 0.0_DFP, 0.5_DFP, 2, alu, jlu, ju, 5, w, jw, &
  iperm, ierr)
CALL OK(ierr .EQ. -5, "zero row")
CALL OK(ALL(ja .EQ. [1, 2, 1, 2]), &
        "errors: the column numbers stay the same")

END PROGRAM main
