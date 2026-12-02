!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: isnear(got, expected, eps, msg) compares the ratio with one

PROGRAM main
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: diago_unit
USE Test_Method, ONLY: isnear
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: test_unit
USE Test_Method, ONLY: tests
IMPLICIT NONE

INTEGER :: iunit, nlines, saved(3)
CHARACTER(200) :: lines(10)

! Test 1: the default tolerance is EPSILON(got)
CALL StartCapture()
CALL isnear(0.1_DFP, 0.1_DFP)
CALL isnear(-0.1_DFP, -0.1_DFP, msg="negative")
CALL isnear(0.1_DFP, 0.2_DFP, msg="different")
CALL StopCapture()

CALL OK(lines(1) .EQ. "ok 1", "equal values")
CALL OK(lines(2) .EQ. "ok 2 - negative", "equal negative values")
CALL OK(lines(3) .EQ. "not ok 3 - different", "different values")
CALL OK(nlines .EQ. 6, "a failed test writes three diagnostics")
CALL OK(lines(4) .EQ. '#    Failed test: "different"', &
        "name of failed test")

! Test 2: a given tolerance; the limit is included
CALL StartCapture()
CALL isnear(2.0_DFP, 1.0_DFP, 1.0_DFP, "limit")
CALL isnear(1.5_DFP, 1.0_DFP, 1.0_DFP, "inside")
CALL isnear(4.0_DFP, 1.0_DFP, 1.0_DFP, "outside")
CALL StopCapture()

CALL OK(lines(1) .EQ. "ok 1 - limit", "a ratio at the limit is ok")
CALL OK(lines(2) .EQ. "ok 2 - inside", "inside the tolerance")
CALL OK(lines(3) .EQ. "not ok 3 - outside", "outside the tolerance")

! Test 3: opposite signs are never near for a small tolerance
CALL StartCapture()
CALL isnear(-1.0_DFP, 1.0_DFP, 0.5_DFP, "sign")
CALL StopCapture()

CALL OK(lines(1) .EQ. "not ok 1 - sign", "opposite signs")

CONTAINS

! Sends the test output to a scratch file and restarts the numbering
SUBROUTINE StartCapture()
  saved = [test_unit, diago_unit, tests]
  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  test_unit = iunit
  diago_unit = iunit
  tests = 0
END SUBROUTINE StartCapture

! Restores the test output and reads the captured lines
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
    nlines = nlines + 1
    lines(nlines) = aline
  END DO
  CLOSE (iunit)
END SUBROUTINE StopCapture

END PROGRAM main
