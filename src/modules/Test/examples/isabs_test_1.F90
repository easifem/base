!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: isabs(got, expected, eps, msg) uses an absolute tolerance

PROGRAM main
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: diago_unit
USE Test_Method, ONLY: isabs
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: test_unit
USE Test_Method, ONLY: tests
IMPLICIT NONE

INTEGER :: iunit, nlines, saved(3)
CHARACTER(200) :: lines(10)

! Test 1: the default tolerance is EPSILON(got)
CALL StartCapture()
CALL isabs(0.1_DFP, 0.1_DFP)
CALL isabs(0.0_DFP, 0.0_DFP, msg="zero")
CALL isabs(1.0_DFP, 1.0_DFP + 4.0_DFP * EPSILON(1.0_DFP), msg="far")
CALL StopCapture()

CALL OK(lines(1) .EQ. "ok 1", "equal values")
CALL OK(lines(2) .EQ. "ok 2 - zero", "equal zeros")
CALL OK(lines(3) .EQ. "not ok 3 - far", "outside the default tolerance")
CALL OK(nlines .EQ. 6, "a failed test writes three diagnostics")
CALL OK(lines(4) .EQ. '#    Failed test: "far"', "name of failed test")
CALL OK(INDEX(lines(5), "got: 1.0") .GT. 0, "got")
CALL OK(INDEX(lines(6), "expected: 1.0") .GT. 0, "expected")

! Test 2: a given tolerance
CALL StartCapture()
CALL isabs(1.0_DFP, 1.5_DFP, 1.0_DFP, "inside")
CALL isabs(-1.5_DFP, -1.0_DFP, 1.0_DFP, "negative")
CALL isabs(1.0_DFP, 2.0_DFP, 1.0_DFP, "limit")
CALL StopCapture()

CALL OK(lines(1) .EQ. "ok 1 - inside", "inside the tolerance")
CALL OK(lines(2) .EQ. "ok 2 - negative", "negative values")
CALL OK(lines(3) .EQ. "not ok 3 - limit", &
        "a difference equal to eps is not ok")

! Test 3: outside of a given tolerance
CALL StartCapture()
CALL isabs(1.0_DFP, 3.0_DFP, 1.0_DFP, "outside")
CALL StopCapture()

CALL OK(lines(1) .EQ. "not ok 1 - outside", "outside the tolerance")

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
