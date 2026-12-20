!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find the connected components of a matrix

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetConnectedComponents
USE Test_Method, ONLY: OK
IMPLICIT NONE

! The matrix has three components: the rows 1 and 3, the rows 2 and 5, and
! the isolated row 4
!   | 1 0 2 0 0 |
!   | 0 3 0 0 0 |
!   | 0 0 4 0 0 |
!   | 0 0 0 5 0 |
!   | 0 6 0 0 7 |
INTEGER(I4B) :: ja(7), ia(6), lccnex(0:3), kpw(5), mark(5), mxccnx, ier

ja = [1, 3, 2, 3, 4, 2, 5]
ia = [1, 3, 4, 5, 6, 8]

! Test 1: there is room for exactly three components
mxccnx = 3
CALL CSRGetConnectedComponents(5, 0, mxccnx, lccnex, kpw, ia, ja, mark, 0, &
  ier)
CALL OK(ier .EQ. 0 .AND. mxccnx .EQ. 3, "number of components")
CALL OK(ALL(mark .EQ. [1, 2, 1, 3, 2]), &
        "component of each row")
CALL OK(ALL(kpw .EQ. [1, 3, 2, 5, 4]), &
        "rows, component by component")
CALL OK(ALL(lccnex .EQ. [3, 2, 4, 5]), &
        "number of components, and their last positions")

! Test 2: there is room for two components only
mxccnx = 2
CALL CSRGetConnectedComponents(5, 0, mxccnx, lccnex, kpw, ia, ja, mark, 0, &
  ier)
CALL OK(ier .LT. 0, "too many components")

END PROGRAM main
