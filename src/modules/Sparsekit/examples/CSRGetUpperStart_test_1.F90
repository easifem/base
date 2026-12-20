!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find the start of the upper part of each row

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetUpperStart
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ja(7), ia(4), ju(3)

! Test 1: each row has a diagonal element
!   | x x . |
!   | x x x |
!   | . x x |
ja = [1, 2, 1, 2, 3, 2, 3]
ia = [1, 3, 6, 8]
CALL CSRGetUpperStart(3, ja, ia, ju)
CALL OK(ALL(ju .EQ. [1, 4, 7]), &
        "positions of the diagonal elements")

! Test 2: row 1 starts above the diagonal, row 2 is empty, and row 3 has
! only an element below the diagonal
ja(1:2) = [3, 1]
ia = [1, 2, 2, 3]
CALL CSRGetUpperStart(3, ja, ia, ju)
CALL OK(ALL(ju .EQ. [1, 0, 0]), &
        "without diagonal elements")

END PROGRAM main
