!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Arange for integers, with and without increment

PROGRAM main
USE ArangeUtility, ONLY: Arange
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the default increment is 1 and iend is included
CALL OK(IsSame(Arange(1_I4B, 5_I4B), &
               [1_I4B, 2_I4B, 3_I4B, 4_I4B, 5_I4B]), &
        "default increment")

! Test 2: increment lands exactly on iend
CALL OK(IsSame(Arange(1_I4B, 10_I4B, 3_I4B), &
               [1_I4B, 4_I4B, 7_I4B, 10_I4B]), &
        "iend is included when it is reached")

! Test 3: increment skips iend
CALL OK(IsSame(Arange(1_I4B, 10_I4B, 2_I4B), &
               [1_I4B, 3_I4B, 5_I4B, 7_I4B, 9_I4B]), &
        "values do not go past iend")

! Test 4: negative start value
CALL OK(IsSame(Arange(-3_I4B, 3_I4B, 3_I4B), &
               [-3_I4B, 0_I4B, 3_I4B]), &
        "negative istart")

! Test 5: negative increment gives a decreasing range
CALL OK(IsSame(Arange(10_I4B, 1_I4B, -3_I4B), &
               [10_I4B, 7_I4B, 4_I4B, 1_I4B]), &
        "negative increment reaches iend")
CALL OK(IsSame(Arange(9_I4B, 2_I4B, -3_I4B), &
               [9_I4B, 6_I4B, 3_I4B]), &
        "negative increment does not go past iend")

! Test 6: istart equal to iend gives one value
CALL OK(IsSame(Arange(3_I4B, 3_I4B), [3_I4B]), &
        "istart equal to iend")

! Test 7: increment larger than the range gives istart only
CALL OK(IsSame(Arange(1_I4B, 4_I4B, 10_I4B), [1_I4B]), &
        "increment larger than the range")

! Test 8: empty ranges
CALL OK(SIZE(Arange(5_I4B, 4_I4B)) .EQ. 0, &
        "empty when iend is istart - 1")
CALL OK(SIZE(Arange(5_I4B, 1_I4B)) .EQ. 0, &
        "empty when iend is less than istart")
CALL OK(SIZE(Arange(1_I4B, 5_I4B, -1_I4B)) .EQ. 0, &
        "empty when increment points away from iend")

CONTAINS

PURE FUNCTION IsSame(a, b) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: a(:)
  !! computed values
  INTEGER(I4B), INTENT(IN) :: b(:)
  !! expected values
  LOGICAL(LGT) :: ans
  !! true if size and values are the same

  ans = SIZE(a) .EQ. SIZE(b)
  IF (ans) ans = ALL(a .EQ. b)
END FUNCTION IsSame

END PROGRAM main
