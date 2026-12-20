!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Permute a real vector in place

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: PermuteRealVector
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: x(3)
INTEGER(I4B) :: perm(3)

! Test 1: element 1 moves to position 2, 2 to 3, and 3 to 1
x = [10.0_DFP, 20.0_DFP, 30.0_DFP]
perm = [2, 3, 1]
CALL PermuteRealVector(3, x, perm)
CALL OK(ALL(ABS(x - [30.0_DFP, 10.0_DFP, 20.0_DFP]) .LT. tol), &
        "permuted vector")
CALL OK(ALL(perm .EQ. [2, 3, 1]), &
        "perm is the same as before")

! Test 2: the identity permutation
perm = [1, 2, 3]
CALL PermuteRealVector(3, x, perm)
CALL OK(ALL(ABS(x - [30.0_DFP, 10.0_DFP, 20.0_DFP]) .LT. tol), &
        "identity: the vector stays the same")

END PROGRAM main
