!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Partition a graph in two directions

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: PartitionByLevelSets
USE Test_Method, ONLY: OK
IMPLICIT NONE

! The graph is a line: 1 - 2 - 3 - 4 - 5 - 6 - 7 - 8
INTEGER(I4B) :: ja(14), ia(9), riord(8), map(8), mapptr(9), mask(8)
INTEGER(I4B) :: levels(9), iwk(11), ndom

ja = [2, 1, 3, 2, 4, 3, 5, 4, 6, 5, 7, 6, 8, 7]
ia = [1, 2, 4, 6, 8, 10, 12, 14, 15]

! Test 1: two large domains, starting from node 1
riord(1) = 1
CALL PartitionByLevelSets(8, ja, ia, 2, 1, 1, riord, ndom, map, mapptr, &
  mask, levels, iwk)
CALL OK(ndom .EQ. 2, "two domains: number")
CALL OK(ALL(mapptr(1:3) .EQ. [1, 5, 9]), &
        "two domains: pointers")
CALL OK(ALL(map .EQ. [1, 2, 3, 4, 5, 6, 7, 8]), &
        "two domains: nodes")

! Test 2: cut each large domain into two small domains. The routine starts at
! the last node of each large domain.
riord(1) = 1
CALL PartitionByLevelSets(8, ja, ia, 2, 2, 1, riord, ndom, map, mapptr, &
  mask, levels, iwk)
CALL OK(ndom .EQ. 4, "four domains: number")
CALL OK(ALL(mapptr(1:5) .EQ. [1, 3, 5, 7, 9]), &
        "four domains: pointers")
CALL OK(ALL(map .EQ. [4, 3, 2, 1, 8, 7, 6, 5]), &
        "four domains: nodes")
CALL OK(ALL(mask .EQ. [1, 1, 1, 1, 2, 2, 2, 2]), &
        "four domains: large domain of each node")

END PROGRAM main
