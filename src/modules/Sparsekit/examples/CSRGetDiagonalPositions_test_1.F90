!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find the positions of the diagonal elements

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetDiagonalPositions
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ja(6), ia(4), idiag(3)

! The pattern of the matrix is
!   | x x . |
!   | x x x |
!   | . x . |
ja = [1, 2, 1, 2, 3, 2]
ia = [1, 3, 6, 7]
CALL CSRGetDiagonalPositions(3, ja, ia, idiag)

! Row 3 has no diagonal element
CALL OK(ALL(idiag .EQ. [1, 4, 0]), &
        "position of each diagonal element")

END PROGRAM main
