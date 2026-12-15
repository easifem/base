!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Arange for reals, with and without increment

PROGRAM main
USE ArangeUtility, ONLY: Arange
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: the default increment is 1 and iend is included
CALL OK(IsSame(Arange(0.0_DFP, 3.0_DFP), &
               [0.0_DFP, 1.0_DFP, 2.0_DFP, 3.0_DFP]), &
        "default increment")

! Test 2: increment lands exactly on iend
CALL OK(IsSame(Arange(1.0_DFP, 10.0_DFP, 3.0_DFP), &
               [1.0_DFP, 4.0_DFP, 7.0_DFP, 10.0_DFP]), &
        "iend is included when it is reached")

! Test 3: iend is included even if increment is not exact in binary
BLOCK
  REAL(DFP) :: expected(11)
  INTEGER(I4B) :: ii

  expected = [(REAL(ii, DFP) / 10.0_DFP, ii=0, 10)]
  CALL OK(IsSame(Arange(0.0_DFP, 1.0_DFP, 0.1_DFP), expected), &
          "increment 0.1 gives 11 values in [0, 1]")
END BLOCK

! Test 4: increment skips iend
CALL OK(IsSame(Arange(0.0_DFP, 2.25_DFP, 1.0_DFP), &
               [0.0_DFP, 1.0_DFP, 2.0_DFP]), &
        "iend is not reached")

! Test 5: negative start value
CALL OK(IsSame(Arange(-1.0_DFP, 1.0_DFP, 0.5_DFP), &
               [-1.0_DFP, -0.5_DFP, 0.0_DFP, 0.5_DFP, 1.0_DFP]), &
        "negative istart")

! Test 6: negative increment gives a decreasing range
CALL OK(IsSame(Arange(1.0_DFP, 0.0_DFP, -0.25_DFP), &
               [1.0_DFP, 0.75_DFP, 0.5_DFP, 0.25_DFP, 0.0_DFP]), &
        "negative increment")

! Test 7: istart equal to iend gives one value
CALL OK(IsSame(Arange(2.0_DFP, 2.0_DFP), [2.0_DFP]), &
        "istart equal to iend")

! Test 8: empty ranges
CALL OK(SIZE(Arange(1.0_DFP, 0.0_DFP)) .EQ. 0, &
        "empty when iend is less than istart")
CALL OK(SIZE(Arange(0.0_DFP, 1.0_DFP, -0.25_DFP)) .EQ. 0, &
        "empty when increment points away from iend")

CONTAINS

PURE FUNCTION IsSame(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  !! computed values
  REAL(DFP), INTENT(IN) :: b(:)
  !! expected values
  LOGICAL(LGT) :: ans
  !! true if size and values are the same

  ans = SIZE(a) .EQ. SIZE(b)
  IF (ans) ans = ALL(ABS(a - b) .LT. tol)
END FUNCTION IsSame

END PROGRAM main
