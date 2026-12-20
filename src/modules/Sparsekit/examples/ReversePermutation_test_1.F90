!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Reverse a permutation

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: ReversePermutation
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: riord(5)

! Test 1: an odd number of values
riord = [3, 2, 4, 1, 5]
CALL ReversePermutation(5, riord)
CALL OK(ALL(riord .EQ. [5, 1, 4, 2, 3]), &
        "five values")

! Test 2: an even number of values. The last value stays the same.
CALL ReversePermutation(4, riord)
CALL OK(ALL(riord .EQ. [2, 4, 1, 5, 3]), &
        "four values")

END PROGRAM main
