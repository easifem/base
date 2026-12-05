!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: isnear does not divide by zero if expected is zero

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

! Test 1: expected = 0 passes only if got = 0
CALL StartCapture()
CALL isnear(0.0_DFP, 0.0_DFP, msg="zeros")
CALL isnear(0.0_DFP, 0.0_DFP, 1.0_DFP, "zeros with eps")
CALL isnear(1.0E-300_DFP, 0.0_DFP, 1.0_DFP, "tiny and zero")
CALL StopCapture()

CALL OK(lines(1) .EQ. "ok 1 - zeros", "two zeros")
CALL OK(lines(2) .EQ. "ok 2 - zeros with eps", "two zeros with eps")
CALL OK(lines(3) .EQ. "not ok 3 - tiny and zero", &
        "a nonzero value and zero")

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
