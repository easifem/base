!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find the block rows of a CSR matrix

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetBlockRows
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ja(7), ia(4), nr, kvstr(4)

! Test 1: rows 1 and 2 have the same pattern
!   | x x x |
!   | x x x |
!   | . . x |
ja = [1, 2, 3, 1, 2, 3, 3]
ia = [1, 4, 7, 8]
CALL CSRGetBlockRows(3, ia, ja, nr, kvstr)
CALL OK(nr .EQ. 2, "number of block rows")
CALL OK(ALL(kvstr(1:3) .EQ. [1, 3, 4]), &
        "first row of each block row")

! Test 2: rows 1 and 3 have the same pattern, but they are not neighbours
!   | x . x |
!   | . x . |
!   | x . x |
ja(1:5) = [1, 3, 2, 1, 3]
ia = [1, 3, 4, 6]
CALL CSRGetBlockRows(3, ia, ja, nr, kvstr)
CALL OK(nr .EQ. 3, "no equal neighbours: number of block rows")
CALL OK(ALL(kvstr .EQ. [1, 2, 3, 4]), &
        "no equal neighbours: first row of each block row")

END PROGRAM main
