!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: todo(msg, howmany) marks the next tests as TODO

PROGRAM main
USE Test_Method, ONLY: diago_unit
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: test_unit
USE Test_Method, ONLY: tests
USE Test_Method, ONLY: todo
USE Test_Method, ONLY: todomsg
IMPLICIT NONE

INTEGER :: iunit, nlines, saved(3)
CHARACTER(200) :: lines(10)

! Test 1: todo without arguments marks the next test only
CALL StartCapture()
CALL todo()
CALL OK(.FALSE., "first")
CALL OK(.TRUE., "second")
CALL StopCapture()

CALL OK(nlines .EQ. 2, "todo: one line per test")
CALL OK(lines(1) .EQ. "not ok 1 - first # TODO", "todo: first is marked")
CALL OK(lines(2) .EQ. "ok 2 - second", "todo: second is not marked")

! Test 2: a test without message
CALL StartCapture()
CALL todo()
CALL OK(.FALSE.)
CALL StopCapture()

CALL OK(lines(1) .EQ. "not ok 1 - # TODO", "todo: test without message")

! Test 3: todo with a reason
CALL StartCapture()
CALL todo("later")
CALL OK(.FALSE., "first")
CALL OK(.TRUE., "second")
CALL StopCapture()

CALL OK(lines(1) .EQ. "not ok 1 - first # TODO: later", "todo(msg)")
CALL OK(lines(2) .EQ. "ok 2 - second", "todo(msg): one test is marked")
CALL OK(todomsg .EQ. "", "todo(msg): the reason is cleared")

! Test 4: todo with a number of tests
CALL StartCapture()
CALL todo(2)
CALL OK(.FALSE., "first")
CALL OK(.TRUE., "second")
CALL OK(.TRUE., "third")
CALL StopCapture()

CALL OK(lines(1) .EQ. "not ok 1 - first # TODO", "todo(2): first")
CALL OK(lines(2) .EQ. "ok 2 - second # TODO", "todo(2): second")
CALL OK(lines(3) .EQ. "ok 3 - third", "todo(2): third is not marked")

! Test 5: todo with a reason and a number of tests
CALL StartCapture()
CALL todo("later", 2)
CALL OK(.FALSE., "first")
CALL OK(.FALSE., "second")
CALL OK(.TRUE., "third")
CALL StopCapture()

CALL OK(lines(1) .EQ. "not ok 1 - first # TODO: later", &
        "todo(msg, 2): first")
CALL OK(lines(2) .EQ. "not ok 2 - second # TODO: later", &
        "todo(msg, 2): second")
CALL OK(lines(3) .EQ. "ok 3 - third", "todo(msg, 2): third is not marked")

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
