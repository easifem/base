!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find a multicolor ordering

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: GetMulticolorOrdering
USE Test_Method, ONLY: OK
IMPLICIT NONE

! The graph is a line: 1 - 2 - 3 - 4 - 5
INTEGER(I4B) :: ja(8), ia(6), kolrs(5), il(4), iord(5), ncol, ierr

ja = [2, 1, 3, 2, 4, 3, 5, 4]
ia = [1, 2, 4, 6, 8, 9]

! Test 1: neighbours have different colors. Two colors are enough.
iord = [1, 2, 3, 4, 5]
CALL GetMulticolorOrdering(5, ja, ia, ncol, kolrs, il, iord, 3, ierr)
CALL OK(ierr .EQ. 0 .AND. ncol .EQ. 2, "number of colors")
CALL OK(ALL(kolrs .EQ. [1, 2, 1, 2, 1]), &
        "color of each node")
CALL OK(ALL(iord .EQ. [1, 4, 2, 5, 3]), &
        "permutation")
CALL OK(ALL(il(1:3) .EQ. [1, 4, 6]), &
        "first row of each color")

! Test 2: one color is not enough
iord = [1, 2, 3, 4, 5]
CALL GetMulticolorOrdering(5, ja, ia, ncol, kolrs, il, iord, 1, ierr)
CALL OK(ierr .EQ. 1, "too few colors")

END PROGRAM main
