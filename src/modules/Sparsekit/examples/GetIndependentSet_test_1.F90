!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find an independent set with a greedy algorithm

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: GetIndependentSet
USE Test_Method, ONLY: OK
IMPLICIT NONE

! The graph is a line: 1 - 2 - 3 - 4 - 5
INTEGER(I4B) :: ja(8), ia(6), iord(5), riord(5), nset
INTEGER(I4B) :: ja2(10), ia2(8)

ja = [2, 1, 3, 2, 4, 3, 5, 4]
ia = [1, 2, 4, 6, 8, 9]

! Test 1: the nodes 1, 3 and 5 have no connections between them
CALL GetIndependentSet(5, ja, ia, nset, iord, riord, .TRUE., 1)
CALL OK(nset .EQ. 3, "size of the set")
CALL OK(ALL(riord .EQ. [1, 3, 5, 2, 4]), &
        "the set comes first")
CALL OK(ALL(iord .EQ. [1, 4, 2, 5, 3]), &
        "permutation")

! Test 2: a nonsymmetric matrix
!   | x x 0 |
!   | 0 x x |
!   | 0 0 x |
! The arrays contain the matrix and then its transpose. The row pointers of
! the transpose start at ia2(5).
ja2 = [1, 2, 2, 3, 3, 1, 1, 2, 2, 3]
ia2 = [1, 3, 5, 6, 6, 7, 9, 11]
CALL GetIndependentSet(3, ja2, ia2, nset, iord, riord, .FALSE., 5)
CALL OK(nset .EQ. 2, "nonsymmetric: size of the set")
CALL OK(ALL(iord(1:3) .EQ. [1, 3, 2]), &
        "nonsymmetric: permutation")

END PROGRAM main
