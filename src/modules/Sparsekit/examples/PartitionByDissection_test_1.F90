!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Partition a graph by recursive dissection

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: PartitionByDissection
USE Test_Method, ONLY: OK
IMPLICIT NONE

! The graph is a line: 1 - 2 - 3 - 4 - 5 - 6 - 7 - 8
INTEGER(I4B) :: ja(14), ia(9), map(8), mapptr(5), mask(8)
INTEGER(I4B) :: levels(9), domsize(4), iptr(4)

ja = [2, 1, 3, 2, 4, 3, 5, 4, 6, 5, 7, 6, 8, 7]
ia = [1, 2, 4, 6, 8, 10, 12, 14, 15]

! Test 1: two domains
CALL PartitionByDissection(8, ja, ia, 2, map, mapptr, mask, levels, &
  domsize, iptr)
CALL OK(ALL(mapptr(1:3) .EQ. [1, 5, 9]), &
        "two domains: pointers")
CALL OK(ALL(map .EQ. [5, 6, 7, 8, 1, 2, 3, 4]), &
        "two domains: nodes")
CALL OK(ALL(mask .EQ. [2, 2, 2, 2, 1, 1, 1, 1]), &
        "two domains: domain of each node")

! Test 2: four domains with two nodes each
CALL PartitionByDissection(8, ja, ia, 4, map, mapptr, mask, levels, &
  domsize, iptr)
CALL OK(ALL(mapptr .EQ. [1, 3, 5, 7, 9]), &
        "four domains: pointers")
CALL OK(ALL(mask(1:7:2) .EQ. mask(2:8:2)), &
        "four domains: pairs of neighbours")

! Test 3: one domain has all nodes
CALL PartitionByDissection(8, ja, ia, 1, map, mapptr, mask, levels, &
  domsize, iptr)
CALL OK(ALL(mapptr(1:2) .EQ. [1, 9]), &
        "one domain: pointers")
CALL OK(ALL(map .EQ. [1, 2, 3, 4, 5, 6, 7, 8]), &
        "one domain: nodes")

END PROGRAM main
