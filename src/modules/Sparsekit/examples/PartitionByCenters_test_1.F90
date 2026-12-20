!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Improve the partition of PartitionByDissection

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: PartitionByCenters
USE Test_Method, ONLY: OK
IMPLICIT NONE

! The graph is a line: 1 - 2 - 3 - 4 - 5 - 6
INTEGER(I4B) :: ja(10), ia(7), riord(6), dom(6), idom(9), mask(6)
INTEGER(I4B) :: jwk(19), link(7)

ja = [2, 1, 3, 2, 4, 3, 5, 4, 6, 5]
ia = [1, 2, 4, 6, 8, 10, 11]

! Test 1: the domains grow from their centers, the nodes 5 and 2
CALL PartitionByCenters(6, ja, ia, 2, riord, dom, idom, mask, jwk, link)
CALL OK(ALL(idom(1:3) .EQ. [1, 4, 7]), &
        "two domains: pointers")
CALL OK(ALL(mask .EQ. [2, 2, 2, 1, 1, 1]), &
        "two domains: domain of each node")
CALL OK(ALL(mask(dom(1:3)) .EQ. 1), "two domains: nodes of domain 1")

! Test 2: one domain has all nodes
CALL PartitionByCenters(6, ja, ia, 1, riord, dom, idom, mask, jwk, link)
CALL OK(ALL(idom(1:2) .EQ. [1, 7]), &
        "one domain: pointers")
CALL OK(ALL(mask .EQ. [1, 1, 1, 1, 1, 1]), &
        "one domain: domain of each node")

! Test 3: more domains than nodes. The last two domains are empty.
CALL PartitionByCenters(6, ja, ia, 8, riord, dom, idom, mask, jwk, link)
CALL OK(ALL(idom .EQ. [1, 2, 3, 4, 5, 6, 7, 7, 7]), &
        "eight domains: pointers")

END PROGRAM main
