!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: isabs passes equal values when eps is zero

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

! Test 1: a zero tolerance accepts equal values only
CALL StartCapture()
CALL isabs(0.0_DFP, 0.0_DFP, 0.0_DFP, "zeros")
CALL isabs(2.5_DFP, 2.5_DFP, 0.0_DFP, "equal")
CALL isabs(1.0_DFP, 2.0_DFP, 0.0_DFP, "different")
CALL StopCapture()

CALL OK(lines(1) .EQ. "ok 1 - zeros", "equal zeros with eps = 0")
CALL OK(lines(2) .EQ. "ok 2 - equal", "equal values with eps = 0")
CALL OK(lines(3) .EQ. "not ok 3 - different", &
        "different values with eps = 0")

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
