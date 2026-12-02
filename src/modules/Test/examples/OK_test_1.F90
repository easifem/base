!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: OK(condition, msg) writes one test line

PROGRAM main
USE Test_Method, ONLY: diago_unit
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: test_unit
USE Test_Method, ONLY: tests
IMPLICIT NONE

INTEGER :: iunit, nlines, saved(3)
CHARACTER(200) :: lines(10)

! Test 1: a test line has a status, a number and a message
CALL StartCapture()
CALL OK(.TRUE.)
CALL OK(.TRUE., "good")
CALL OK(.FALSE.)
CALL OK(.FALSE., "bad  ")
CALL StopCapture()

CALL OK(nlines .EQ. 4, "one line per call")
CALL OK(lines(1) .EQ. "ok 1", "true without message")
CALL OK(lines(2) .EQ. "ok 2 - good", "true with message")
CALL OK(lines(3) .EQ. "not ok 3", "false without message")
CALL OK(lines(4) .EQ. "not ok 4 - bad", "false with message")

! Test 2: each call adds one to tests
BLOCK
  INTEGER :: before
  before = tests
  CALL OK(.TRUE., "counting")
  CALL OK(tests .EQ. before + 1, "tests is the number of test lines")
END BLOCK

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
