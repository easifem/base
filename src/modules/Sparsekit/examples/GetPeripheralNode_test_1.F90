!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find a node at the border of a graph

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: GetPeripheralNode
USE Test_Method, ONLY: OK
IMPLICIT NONE

! The graph is a line: 1 - 2 - 3 - 4 - 5
INTEGER(I4B) :: ja(8), ia(6), mask(5), riord(5), levels(6), init, nlev

ja = [2, 1, 3, 2, 4, 3, 5, 4]
ia = [1, 2, 4, 6, 8, 9]

! Test 1: the search starts in the middle and finds one end
init = 3
mask = 1
CALL GetPeripheralNode(5, ja, ia, init, mask, 1, nlev, riord, levels)
CALL OK(init .EQ. 5, "node at the border")
CALL OK(nlev .EQ. 5, "number of levels")
CALL OK(ALL(riord .EQ. [5, 4, 3, 2, 1]), &
        "nodes, level by level")
CALL OK(ALL(levels .EQ. [1, 2, 3, 4, 5, 6]), &
        "first node of each level")

! Test 2: visit only the nodes 1, 2 and 3
init = 2
mask = [1, 1, 1, 0, 0]
CALL GetPeripheralNode(5, ja, ia, init, mask, 1, nlev, riord, levels)
CALL OK(init .EQ. 1 .OR. init .EQ. 3, "mask: node at the border")
CALL OK(nlev .EQ. 3, "mask: number of levels")

END PROGRAM main
