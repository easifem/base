!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: isnear compares infinities, NaN and very large values

PROGRAM main
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_POSITIVE_INF
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_QUIET_NAN
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_VALUE
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: diago_unit
USE Test_Method, ONLY: isnear
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: test_unit
USE Test_Method, ONLY: tests
IMPLICIT NONE

INTEGER :: iunit, nlines, saved(3)
CHARACTER(200) :: lines(10)
REAL(DFP) :: inf, nan, big

inf = IEEE_VALUE(inf, IEEE_POSITIVE_INF)
nan = IEEE_VALUE(nan, IEEE_QUIET_NAN)
big = HUGE(big)

! Test 1: equal infinities pass, different ones fail
CALL StartCapture()
CALL isnear(inf, inf)
CALL isnear(-inf, -inf)
CALL isnear(inf, -inf)
CALL isnear(1.0_DFP, inf)
CALL isnear(inf, 1.0_DFP)
CALL StopCapture()

CALL OK(nlines .EQ. 5, "number of result lines")
CALL OK(lines(1) .EQ. "ok 1", &
        "inf and inf")
CALL OK(lines(2) .EQ. "ok 2", &
        "-inf and -inf")
CALL OK(lines(3) .EQ. "not ok 3", &
        "inf and -inf")
CALL OK(lines(4) .EQ. "not ok 4", &
        "1 and inf")
CALL OK(lines(5) .EQ. "not ok 5", &
        "inf and 1")

! Test 2: NaN never passes
CALL StartCapture()
CALL isnear(nan, nan)
CALL isnear(nan, 1.0_DFP)
CALL isnear(1.0_DFP, nan)
CALL StopCapture()

CALL OK(nlines .EQ. 3, "number of result lines")
CALL OK(lines(1) .EQ. "not ok 1", &
        "NaN and NaN")
CALL OK(lines(2) .EQ. "not ok 2", &
        "NaN and 1")
CALL OK(lines(3) .EQ. "not ok 3", &
        "1 and NaN")

! Test 3: the difference of the two values does not overflow
CALL StartCapture()
CALL isnear(big, big)
CALL isnear(big, -big)
CALL isnear(big, -big, 2.5_DFP)
CALL isnear(big, 0.5_DFP * big, 0.1_DFP)
CALL isnear(big, 0.999_DFP * big, 0.01_DFP)
CALL StopCapture()

CALL OK(nlines .EQ. 5, "number of result lines")
CALL OK(lines(1) .EQ. "ok 1", &
        "equal")
CALL OK(lines(2) .EQ. "not ok 2", &
        "opposite")
CALL OK(lines(3) .EQ. "ok 3", &
        "opposite, large tolerance")
CALL OK(lines(4) .EQ. "not ok 4", &
        "half, small tolerance")
CALL OK(lines(5) .EQ. "ok 5", &
        "close")

CONTAINS

! Sends the test output to a scratch file and restarts the numbering
SUBROUTINE StartCapture()
  saved = [test_unit, diago_unit, tests]
  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  test_unit = iunit
  diago_unit = iunit
  tests = 0
END SUBROUTINE StartCapture

! Restores the test output and reads the result lines, not the diagnostics
SUBROUTINE StopCapture()
  INTEGER :: ios
  CHARACTER(200) :: aline

  test_unit = saved(1)
  diago_unit = saved(2)
  tests = saved(3)
  lines = ""
  nlines = 0
  REWIND (iunit)
  DO
    READ (iunit, "(A)", IOSTAT=ios) aline
    IF (ios .NE. 0 .OR. nlines .EQ. SIZE(lines)) EXIT
    IF (aline(1:1) .EQ. "#") CYCLE
    nlines = nlines + 1
    lines(nlines) = aline
  END DO
  CLOSE (iunit)
END SUBROUTINE StopCapture

END PROGRAM main
