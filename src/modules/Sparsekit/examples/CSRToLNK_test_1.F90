!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a CSR matrix to linked list format

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRToLNK
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ia(4), link(5)

! Test 1: the rows have 2, 1 and 2 elements
ia = [1, 3, 4, 6]
CALL CSRToLNK(3, ia, link)
CALL OK(ALL(ia(1:3) .EQ. [1, 3, 4]), &
        "first element of each row")
CALL OK(ALL(link .EQ. [2, 0, 0, 5, 0]), &
        "next element of the row")

! Test 2: row 2 has no elements
ia = [1, 3, 3, 5]
CALL CSRToLNK(3, ia, link)
CALL OK(ALL(ia(1:3) .EQ. [1, 0, 3]), &
        "empty row: first element of each row")
CALL OK(ALL(link(1:4) .EQ. [2, 0, 4, 0]), &
        "empty row: next element of the row")

END PROGRAM main
