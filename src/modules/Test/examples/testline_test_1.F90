!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: testline(ok, msg, idmsg, gotmsg, expectedmsg)

PROGRAM main
USE Test_Method, ONLY: diago_unit
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: test_unit
USE Test_Method, ONLY: testline
USE Test_Method, ONLY: tests
IMPLICIT NONE

INTEGER :: iunit, nlines, saved(3)
CHARACTER(200) :: lines(10)

! Test 1: a passed test writes no diagnostics
CALL StartCapture()
CALL testline(.TRUE., "good", "id", "got", "expected")
CALL StopCapture()

CALL OK(nlines .EQ. 1, "one line if the test passed")
CALL OK(lines(1) .EQ. "ok 1 - good", "test line")

! Test 2: a failed test writes the three diagnostics
CALL StartCapture()
CALL testline(.FALSE., "bad", "id", "got", "expected")
CALL StopCapture()

CALL OK(nlines .EQ. 4, "four lines if the test failed")
CALL OK(lines(1) .EQ. "not ok 1 - bad", "test line")
CALL OK(lines(2) .EQ. "#    id", "idmsg")
CALL OK(lines(3) .EQ. "#    got", "gotmsg")
CALL OK(lines(4) .EQ. "#    expected", "expectedmsg")

! Test 3: empty diagnostics are not written
CALL StartCapture()
CALL testline(.FALSE., "", "", "got", "")
CALL StopCapture()

CALL OK(nlines .EQ. 2, "only gotmsg is written")
CALL OK(lines(1) .EQ. "not ok 1", "test line without message")
CALL OK(lines(2) .EQ. "#    got", "gotmsg")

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
