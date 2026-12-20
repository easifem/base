!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Permute an integer vector in place

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: PermuteIntVector
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ix(3), perm(3)

! Test 1: element 1 moves to position 2, 2 to 3, and 3 to 1
ix = [10, 20, 30]
perm = [2, 3, 1]
CALL PermuteIntVector(3, ix, perm)
CALL OK(ALL(ix .EQ. [30, 10, 20]), &
        "permuted vector")
CALL OK(ALL(perm .EQ. [2, 3, 1]), &
        "perm is the same as before")

! Test 2: the identity permutation
perm = [1, 2, 3]
CALL PermuteIntVector(3, ix, perm)
CALL OK(ALL(ix .EQ. [30, 10, 20]), &
        "identity: the vector stays the same")

END PROGRAM main
