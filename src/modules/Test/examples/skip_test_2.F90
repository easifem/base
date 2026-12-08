!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: skip(msg) writes a long reason in full

PROGRAM main
USE Test_Method, ONLY: diago_unit
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: skip
USE Test_Method, ONLY: test_unit
USE Test_Method, ONLY: tests
IMPLICIT NONE

INTEGER :: iunit, nlines, saved(3)
CHARACTER(400) :: lines(10)
CHARACTER(200) :: reason

reason = REPEAT("a", 200)

! Test 1: a reason of 200 characters is not cut
CALL StartCapture()
CALL skip(reason)
CALL skip(reason, 2)
CALL StopCapture()

CALL OK(nlines .EQ. 3, "skip(long msg): one line per skipped test")
CALL OK(lines(1) .EQ. "ok 1 # SKIP: "//reason, "skip(long msg)")
CALL OK(lines(2) .EQ. "ok 2 # SKIP: "//reason, "skip(long msg, 2): first")
CALL OK(lines(3) .EQ. "ok 3 # SKIP: "//reason, &
        "skip(long msg, 2): second")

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
  CHARACTER(200) :: iomsg

  test_unit = saved(1)
  diago_unit = saved(2)
  tests = saved(3)
  lines = ""
  nlines = 0
  REWIND (iunit)
  readloop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=iomsg) aline
    IF (ios .NE. 0 .OR. nlines .EQ. SIZE(lines)) EXIT readloop
    nlines = nlines + 1
    lines(nlines) = aline
  END DO readloop
  CLOSE (iunit)
END SUBROUTINE StopCapture

END PROGRAM main
