!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: isrel(got, expected, eps, msg) uses a relative tolerance

PROGRAM main
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: diago_unit
USE Test_Method, ONLY: isrel
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: test_unit
USE Test_Method, ONLY: tests
IMPLICIT NONE

INTEGER :: iunit, nlines, saved(3)
CHARACTER(200) :: lines(10)

! Test 1: the default tolerance scales with the values
CALL StartCapture()
CALL isrel(1008.0_DFP, 1008.0_DFP)
CALL isrel(1.0E-20_DFP, 1.0E-20_DFP, msg="small")
CALL isrel(1.0E+20_DFP, 1.0E+20_DFP, msg="large")
CALL isrel(1008.0_DFP, 1009.0_DFP, msg="different")
CALL StopCapture()

CALL OK(lines(1) .EQ. "ok 1", "equal values")
CALL OK(lines(2) .EQ. "ok 2 - small", "equal small values")
CALL OK(lines(3) .EQ. "ok 3 - large", "equal large values")
CALL OK(lines(4) .EQ. "not ok 4 - different", "different values")

! Test 2: eps is multiplied by ABS(got) + ABS(expected)
CALL StartCapture()
CALL isrel(1008.0_DFP, 1009.0_DFP, 0.5E-3_DFP, "inside")
CALL isrel(-1008.0_DFP, -1009.0_DFP, 0.5E-3_DFP, "negative")
CALL isrel(1008.0_DFP, 1009.0_DFP, 0.5E-4_DFP, "outside")
CALL StopCapture()

CALL OK(lines(1) .EQ. "ok 1 - inside", "inside the tolerance")
CALL OK(lines(2) .EQ. "ok 2 - negative", "negative values")
CALL OK(lines(3) .EQ. "not ok 3 - outside", "outside the tolerance")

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
