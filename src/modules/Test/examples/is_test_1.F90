!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: is(got, expected, msg) for integer, logical and character

PROGRAM main
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: diago_unit
USE Test_Method, ONLY: is
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: test_unit
USE Test_Method, ONLY: tests
IMPLICIT NONE

INTEGER :: iunit, nlines, saved(3)
CHARACTER(200) :: lines(10)

! Test 1: equal values give ok
CALL StartCapture()
CALL is(4_I4B, 4_I4B)
CALL is(4_I4B, 4_I4B, "integer")
CALL is(.TRUE., .TRUE., "logical")
CALL is("Fish", "Fish", "character")
CALL is(" Fish", " Fish")
CALL StopCapture()

CALL OK(nlines .EQ. 5, "equal: one line per call")
CALL OK(lines(1) .EQ. "ok 1", "equal: no message")
CALL OK(lines(2) .EQ. "ok 2 - integer", "equal: integer")
CALL OK(lines(3) .EQ. "ok 3 - logical", "equal: logical")
CALL OK(lines(4) .EQ. "ok 4 - character", "equal: character")
CALL OK(lines(5) .EQ. "ok 5", "equal: character, no message")

! Test 2: different integers give not ok and the two values
CALL StartCapture()
CALL is(4_I4B, 5_I4B, "sum")
CALL StopCapture()

CALL OK(nlines .EQ. 4, "integer: four lines")
CALL OK(lines(1) .EQ. "not ok 1 - sum", "integer: test line")
CALL OK(lines(2) .EQ. '#    Failed test: "sum"', "integer: name")
CALL OK(lines(3) .EQ. "#         got: 4", "integer: got")
CALL OK(lines(4) .EQ. "#    expected: 5", "integer: expected")

! Test 3: without a message the diagnostics show the test number
CALL StartCapture()
CALL is(-4_I4B, 4_I4B)
CALL StopCapture()

CALL OK(lines(1) .EQ. "not ok 1", "no message: test line")
CALL OK(lines(2) .EQ. "#    Failed test no. 1", "no message: number")
CALL OK(lines(3) .EQ. "#         got: -4", "no message: got")

! Test 4: different logicals
CALL StartCapture()
CALL is(.FALSE., .TRUE., "flag")
CALL StopCapture()

CALL OK(lines(1) .EQ. "not ok 1 - flag", "logical: test line")
CALL OK(lines(3) .EQ. "#         got: F", "logical: got")
CALL OK(lines(4) .EQ. "#    expected: T", "logical: expected")

! Test 5: different strings; case and leading blanks matter
CALL StartCapture()
CALL is("D", "d", "case")
CALL StopCapture()

CALL OK(lines(1) .EQ. "not ok 1 - case", "character: test line")
CALL OK(lines(3) .EQ. '#         got: "D"', "character: got")
CALL OK(lines(4) .EQ. '#    expected: "d"', "character: expected")

CALL StartCapture()
CALL is(" Lewis", "Lewis", "blank")
CALL StopCapture()

CALL OK(lines(1) .EQ. "not ok 1 - blank", "character: leading blank")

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
