!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: RandomValue selects all matrix entries with equal probability
!
! Description:
!   The row and the column are independent and uniform, so all 9 entries
!   of a 3x3 matrix are equally likely. The counts of n draws are checked
!   against n/9 with a margin of 1000, about 10 standard deviations.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RandomUtility, ONLY: RandomValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 90000, expected = n / 9, margin = 1000

! Test 1: integer matrix
BLOCK
  INTEGER(I4B) :: i, k, val(3, 3), cnt(9)

  val = RESHAPE([1_I4B, 2_I4B, 3_I4B, 4_I4B, 5_I4B, 6_I4B, &
                 7_I4B, 8_I4B, 9_I4B], [3, 3])
  cnt = 0
  DO i = 1, n
    k = RandomValue(val)
    IF (k .GE. 1_I4B .AND. k .LE. 9_I4B) cnt(k) = cnt(k) + 1
  END DO
  CALL OK(SUM(cnt) .EQ. n, "integer matrix: every value is an entry")
  CALL OK(ALL(ABS(cnt - expected) .LT. margin), &
          "integer matrix: every entry is equally likely")
END BLOCK

! Test 2: real matrix
BLOCK
  INTEGER(I4B) :: i, k, cnt(9)
  REAL(DFP) :: val(3, 3)

  val = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, &
                 7.0_DFP, 8.0_DFP, 9.0_DFP], [3, 3])
  cnt = 0
  DO i = 1, n
    k = NINT(RandomValue(val), KIND=I4B)
    IF (k .GE. 1_I4B .AND. k .LE. 9_I4B) cnt(k) = cnt(k) + 1
  END DO
  CALL OK(SUM(cnt) .EQ. n, "real matrix: every value is an entry")
  CALL OK(ALL(ABS(cnt - expected) .LT. margin), &
          "real matrix: every entry is equally likely")
END BLOCK

END PROGRAM main
