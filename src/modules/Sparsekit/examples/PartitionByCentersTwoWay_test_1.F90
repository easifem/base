!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Improve the partition of PartitionByLevelSets

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: PartitionByCentersTwoWay
USE Test_Method, ONLY: OK
IMPLICIT NONE

! The graph is a line: 1 - 2 - 3 - 4 - 5 - 6
INTEGER(I4B) :: ja(10), ia(7), riord(6), dom(6), idom(7), mask(6)
INTEGER(I4B) :: jwk(19), link(7), ndom

ja = [2, 1, 3, 2, 4, 3, 5, 4, 6, 5]
ia = [1, 2, 4, 6, 8, 10, 11]

! Test 1: the domains grow from their centers, the nodes 2 and 5
riord(1) = 1
CALL PartitionByCentersTwoWay(6, ja, ia, 2, 1, 1, riord, ndom, dom, idom, &
  mask, jwk, link)
CALL OK(ndom .EQ. 2, "number of domains")
CALL OK(ALL(idom(1:3) .EQ. [1, 4, 7]), &
        "pointers")
CALL OK(ALL(mask .EQ. [1, 1, 1, 2, 2, 2]), &
        "domain of each node")
CALL OK(ALL(mask(dom(1:3)) .EQ. 1), "nodes of domain 1")
CALL OK(ALL(mask(dom(4:6)) .EQ. 2), "nodes of domain 2")

END PROGRAM main
