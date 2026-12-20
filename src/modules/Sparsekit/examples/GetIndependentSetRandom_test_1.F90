!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find an independent set in a random order

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Sparsekit, ONLY: GetIndependentSetRandom
USE Test_Method, ONLY: OK
IMPLICIT NONE

! The graph is a star. Node 1 is connected to the nodes 2, 3 and 4.
!   | x x x x |
!   | x x     |
!   | x   x   |
!   | x     x |
! The set is either node 1, or the nodes 2, 3 and 4
INTEGER(I4B) :: ja(10), ia(5), iord(4), riord(4), k, nset
LOGICAL(LGT) :: isok
INTEGER(I4B) :: ja2(10), ia2(8)

ja = [1, 2, 3, 4, 1, 2, 1, 3, 1, 4]
ia = [1, 5, 7, 9, 11]

! Test 1: repeat the search, because the order is random
isok = .TRUE.
DO k = 1, 20
  CALL GetIndependentSetRandom(4, ja, ia, nset, iord, riord, .TRUE., 1)
  IF (nset .EQ. 1) THEN
    isok = isok .AND. riord(1) .EQ. 1
  ELSE
    isok = isok .AND. nset .EQ. 3 .AND. riord(4) .EQ. 1
  END IF
  isok = isok .AND. ALL(riord(iord) .EQ. [1, 2, 3, 4])
END DO
CALL OK(isok, "the set is independent")

! Test 2: a nonsymmetric matrix
!   | x x 0 |
!   | 0 x x |
!   | 0 0 x |
! The arrays contain the matrix and then its transpose. The row pointers of
! the transpose start at ia2(5).
ja2 = [1, 2, 2, 3, 3, 1, 1, 2, 2, 3]
ia2 = [1, 3, 5, 6, 6, 7, 9, 11]
! The set is either node 2, or the nodes 1 and 3
isok = .TRUE.
DO k = 1, 20
  CALL GetIndependentSetRandom(3, ja2, ia2, nset, iord, riord, .FALSE., 5)
  IF (nset .EQ. 1) THEN
    isok = isok .AND. riord(1) .EQ. 2
  ELSE
    isok = isok .AND. nset .EQ. 2 .AND. riord(3) .EQ. 2
  END IF
END DO
CALL OK(isok, "nonsymmetric: the set is independent")

END PROGRAM main
