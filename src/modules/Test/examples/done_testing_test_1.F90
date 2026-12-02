!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: done_testing() writes the plan at the end of the test output

PROGRAM main
USE Test_Method, ONLY: diago_unit
USE Test_Method, ONLY: done_testing
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: test_unit
USE Test_Method, ONLY: tests
IMPLICIT NONE

INTEGER :: iunit, nlines, saved(3)
CHARACTER(200) :: lines(10)

! Test 1: the plan is the number of tests so far; it is written once
CALL StartCapture()
CALL OK(.TRUE., "first")
CALL OK(.TRUE., "second")
CALL done_testing()
CALL done_testing()
CALL StopCapture()

CALL OK(nlines .EQ. 3, "two test lines and one plan line")
CALL OK(lines(1) .EQ. "ok 1 - first", "first test line")
CALL OK(lines(2) .EQ. "ok 2 - second", "second test line")
CALL OK(lines(3) .EQ. "1..2", "plan line")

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
