!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: skip(msg, howmany) writes skipped test lines

PROGRAM main
USE Test_Method, ONLY: diago_unit
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: skip
USE Test_Method, ONLY: test_unit
USE Test_Method, ONLY: tests
IMPLICIT NONE

INTEGER :: iunit, nlines, saved(3)
CHARACTER(200) :: lines(10)

! Test 1: the four forms of skip
CALL StartCapture()
CALL skip()
CALL skip("no network")
CALL skip(2)
CALL skip("no disk", 2)
CALL OK(.TRUE., "next")
CALL StopCapture()

CALL OK(nlines .EQ. 7, "one line per skipped test")
CALL OK(lines(1) .EQ. "ok 1 # SKIP", "skip")
CALL OK(lines(2) .EQ. "ok 2 # SKIP: no network", "skip(msg)")
CALL OK(lines(3) .EQ. "ok 3 # SKIP", "skip(2): first")
CALL OK(lines(4) .EQ. "ok 4 # SKIP", "skip(2): second")
CALL OK(lines(5) .EQ. "ok 5 # SKIP: no disk", "skip(msg, 2): first")
CALL OK(lines(6) .EQ. "ok 6 # SKIP: no disk", "skip(msg, 2): second")
CALL OK(lines(7) .EQ. "ok 7 - next", "skipped tests are counted")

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
