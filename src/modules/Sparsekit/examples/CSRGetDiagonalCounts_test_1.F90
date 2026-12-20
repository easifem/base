!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Count the elements on each diagonal

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetDiagonalCounts
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: dist(5)

! Test 1: the offsets are -2, -1, 0, 1 and 2
!   | x x 0 |
!   | x x x |
!   | 0 0 x |
CALL CSRGetDiagonalCounts(3, 3, [1, 2, 1, 2, 3, 3], [1, 3, 6, 7], dist)
CALL OK(ALL(dist .EQ. [0, 1, 3, 2, 0]), &
        "square matrix")

! Test 2: the offsets are -1, 0, 1 and 2
!   | x 0 x |
!   | 0 x 0 |
CALL CSRGetDiagonalCounts(2, 3, [1, 3, 2], [1, 3, 4], dist)
CALL OK(ALL(dist(1:4) .EQ. [0, 2, 0, 1]), &
        "matrix with two rows and three columns")

END PROGRAM main
