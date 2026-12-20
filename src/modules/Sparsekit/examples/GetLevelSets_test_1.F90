!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find the level sets of a graph

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: GetLevelSets
USE Test_Method, ONLY: OK
IMPLICIT NONE

! The graph is a line: 1 - 2 - 3 - 4 - 5
INTEGER(I4B) :: ja(8), ia(6), iperm(5), mask(5), riord(5), levels(6), nlev

ja = [2, 1, 3, 2, 4, 3, 5, 4]
ia = [1, 2, 4, 6, 8, 9]

! Test 1: start from node 3. The levels are 3, then 2 and 4, then 1 and 5.
iperm = 0
mask = 1
riord(1) = 3
CALL GetLevelSets(5, ja, ia, 1, iperm, mask, 1, riord, levels, nlev)
CALL OK(nlev .EQ. 3, "number of levels")
CALL OK(ALL(riord .EQ. [3, 2, 4, 1, 5]), &
        "nodes, level by level")
CALL OK(ALL(levels(1:4) .EQ. [1, 2, 4, 6]), &
        "first node of each level")

! Test 2: visit only the nodes 1, 2 and 3
mask = [1, 1, 1, 0, 0]
riord(1) = 1
CALL GetLevelSets(5, ja, ia, 1, iperm, mask, 1, riord, levels, nlev)
CALL OK(nlev .EQ. 3, "mask: number of levels")
CALL OK(ALL(riord(1:3) .EQ. [1, 2, 3]), &
        "mask: nodes")
CALL OK(ALL(mask .EQ. [1, 1, 1, 0, 0]), &
        "the mask is the same as before")

! Test 3: two separate lines, 1 - 2 and 3 - 4. The order iperm gives the new
! start, which is node 4.
iperm(1:4) = [4, 3, 2, 1]
mask = 1
riord(1) = 1
CALL GetLevelSets(4, [2, 1, 4, 3], [1, 2, 3, 4, 5], 1, iperm, mask, 1, &
  riord, levels, nlev)
CALL OK(nlev .EQ. 4, "two parts: number of levels")
CALL OK(ALL(riord(1:4) .EQ. [1, 2, 4, 3]), &
        "two parts: nodes")

END PROGRAM main
