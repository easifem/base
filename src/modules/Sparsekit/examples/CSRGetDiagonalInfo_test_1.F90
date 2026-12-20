!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Count the elements on each diagonal

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetDiagonalInfo
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ja(7), ia(4), ind(5), idiag

! The pattern of the matrix is
!   | x x . |
!   | x x x |
!   | . x x |
ja = [1, 2, 1, 2, 3, 2, 3]
ia = [1, 3, 6, 8]
CALL CSRGetDiagonalInfo(3, ja, ia, ind, idiag)

CALL OK(idiag .EQ. 3, "number of diagonals with elements")
! The offsets of the diagonals are -2, -1, 0, 1, 2
CALL OK(ALL(ind .EQ. [0, 2, 3, 2, 0]), &
        "number of elements on each diagonal")

END PROGRAM main
