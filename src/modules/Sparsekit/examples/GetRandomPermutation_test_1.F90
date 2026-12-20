!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Generate a random permutation

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: GetRandomPermutation
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: iord(10), iord2(10), i, n
INTEGER, ALLOCATABLE :: seed(:)

! Test 1: each number from 1 to 10 occurs once
CALL RANDOM_SEED(SIZE=n)
ALLOCATE (seed(n))
seed = 123
CALL RANDOM_SEED(PUT=seed)
CALL GetRandomPermutation(10, iord, 0)
CALL OK(ALL([(COUNT(iord .EQ. i), i=1, 10)] .EQ. 1), "permutation")

! Test 2: the same seed gives the same permutation
CALL RANDOM_SEED(PUT=seed)
CALL GetRandomPermutation(10, iord2, 0)
CALL OK(ALL(iord .EQ. iord2), "same seed")

END PROGRAM main
