!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find an independent set from a vertex cover

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: GetIndependentSetVertexCover
USE Test_Method, ONLY: OK
IMPLICIT NONE

! The graph is a star. Node 1 is connected to the nodes 2, 3 and 4.
!   | x x x x |
!   | x x     |
!   | x   x   |
!   | x     x |
INTEGER(I4B) :: ja(10), ia(5), iord(4), riord(4), iw(4), nset
INTEGER(I4B) :: ja2(10), ia2(8)

ja = [1, 2, 3, 4, 1, 2, 1, 3, 1, 4]
ia = [1, 5, 7, 9, 11]

! Test 1: the routine removes node 1, so the set has the nodes 2, 3 and 4
CALL GetIndependentSetVertexCover(4, ja, ia, nset, iord, riord, iw, .TRUE., 1)
CALL OK(nset .EQ. 3, "size of the set")
CALL OK(iord(1) .EQ. 4, "node 1 is the last one")
CALL OK(ALL(riord(iord) .EQ. [1, 2, 3, 4]), &
        "inverse permutation")

! Test 2: a nonsymmetric matrix
!   | x x 0 |
!   | 0 x x |
!   | 0 0 x |
! The arrays contain the matrix and then its transpose. The row pointers of
! the transpose start at ia2(5).
ja2 = [1, 2, 2, 3, 3, 1, 1, 2, 2, 3]
ia2 = [1, 3, 5, 6, 6, 7, 9, 11]
CALL GetIndependentSetVertexCover(3, ja2, ia2, nset, iord, riord, iw, &
  .FALSE., 5)
CALL OK(nset .EQ. 2, "nonsymmetric: size of the set")
CALL OK(iord(2) .EQ. 3, "nonsymmetric: node 2 is the last one")

! Test 3: a diagonal matrix has no connections
CALL GetIndependentSetVertexCover(3, [1, 2, 3], [1, 2, 3, 4], nset, iord, &
  riord, iw, .TRUE., 1)
CALL OK(nset .EQ. 3, "diagonal matrix: all nodes")

END PROGRAM main
