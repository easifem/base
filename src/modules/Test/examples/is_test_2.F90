!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: is(got, expected, msg) accepts strings longer than 108 characters

PROGRAM main
USE Test_Method, ONLY: diago_unit
USE Test_Method, ONLY: is
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: test_unit
USE Test_Method, ONLY: tests
IMPLICIT NONE

INTEGER :: iunit, nlines, saved(3)
CHARACTER(400) :: lines(10)

! Test 1: equal long strings give ok
CALL StartCapture()
CALL is(REPEAT("a", 200), REPEAT("a", 200), "long strings")
CALL StopCapture()

CALL OK(nlines .EQ. 1, "equal: one line")
CALL OK(lines(1) .EQ. "ok 1 - long strings", "equal: test line")

! Test 2: different long strings show the full strings
CALL StartCapture()
CALL is(REPEAT("a", 200), REPEAT("b", 200), "different")
CALL StopCapture()

CALL OK(nlines .EQ. 4, "different: four lines")
CALL OK(lines(1) .EQ. "not ok 1 - different", "different: test line")
CALL OK(lines(3) .EQ. '#         got: "'//REPEAT("a", 200)//'"', &
        "different: got")
CALL OK(lines(4) .EQ. '#    expected: "'//REPEAT("b", 200)//'"', &
        "different: expected")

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
  CHARACTER(400) :: aline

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
