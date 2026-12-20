!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Cut the level sets of a graph into domains

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CutLevelSets
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Three levels: node 3, then the nodes 2 and 4, then the nodes 1 and 5
INTEGER(I4B) :: riord(5), levels(4), map(5), mapptr(9), ndom

riord = [3, 2, 4, 1, 5]
levels = [1, 2, 4, 6]

! Test 1: two domains with three and two nodes
CALL CutLevelSets(3, riord, levels, 2, map, mapptr, ndom)
CALL OK(ndom .EQ. 2, "number of domains")
CALL OK(ALL(mapptr(1:3) .EQ. [1, 4, 6]), &
        "pointers")
CALL OK(ALL(map .EQ. [3, 2, 4, 1, 5]), &
        "nodes")

! Test 2: there are only five nodes for eight domains
CALL CutLevelSets(3, riord, levels, 8, map, mapptr, ndom)
CALL OK(ndom .EQ. 5, "too many domains: number")
CALL OK(ALL(mapptr(1:6) .EQ. [1, 2, 3, 4, 5, 6]), &
        "too many domains: pointers")

END PROGRAM main
