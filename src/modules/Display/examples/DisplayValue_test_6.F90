!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: DisplayValue of integers with width 0, such as I0

PROGRAM main
USE Display_Method, ONLY: DisplayValue
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, n
INTEGER(INT32) :: x(3)
CHARACTER(80) :: lines(5)

x = [0_INT32, 5_INT32, 10_INT32]

! Test 1: a string for zeros that is wider than the numbers
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue("v = ", x, fmt="I0", zeroas="none", unit=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 3, "I0, zeroas: three lines")
CALL OK(lines(1) .EQ. "v = none", "I0, zeroas: zero")
CALL OK(lines(2) .EQ. "       5", "I0, zeroas: 5 is on the right")
CALL OK(lines(3) .EQ. "      10", "I0, zeroas: 10 is on the right")

! Test 2: the same without trimming
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue("v = ", x, fmt="I0", zeroas="none", trim="no", unit=u)
CALL ReadLines(u, lines, n)
CALL OK(lines(2) .EQ. "       5", "I0, zeroas, no trim")

! Test 3: the plus sign needs one more character
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue("v = ", x, fmt="SP,I0", unit=u)
CALL ReadLines(u, lines, n)
CALL OK(lines(1) .EQ. "v =  +0", "SP,I0: zero")
CALL OK(lines(2) .EQ. "     +5", "SP,I0: 5")
CALL OK(lines(3) .EQ. "    +10", "SP,I0: 10")

! Test 4: leading zeros
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue("v = ", x, fmt="I0.3", unit=u)
CALL ReadLines(u, lines, n)
CALL OK(lines(2) .EQ. "    005", "I0.3")

! Test 5: the other kinds
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue("v = ", 10_INT8, fmt="SP,I0", unit=u)
CALL DisplayValue("v = ", 10_INT16, fmt="SP,I0", unit=u)
CALL DisplayValue("v = ", 10_INT64, fmt="SP,I0", unit=u)
CALL ReadLines(u, lines, n)
CALL OK(lines(1) .EQ. "v = +10", "INT8, SP,I0")
CALL OK(lines(2) .EQ. "v = +10", "INT16, SP,I0")
CALL OK(lines(3) .EQ. "v = +10", "INT64, SP,I0")

CONTAINS

! Reads all lines of iunit and closes it
SUBROUTINE ReadLines(iunit, buf, nline)
  INTEGER(I4B), INTENT(IN) :: iunit
  CHARACTER(80), INTENT(OUT) :: buf(:)
  INTEGER(I4B), INTENT(OUT) :: nline
  CHARACTER(80) :: line, msg
  INTEGER(I4B) :: ios

  REWIND (iunit)
  buf = ""
  nline = 0
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=msg) line
    IF (ios .NE. 0) EXIT readLoop
    nline = nline + 1
    IF (nline .LE. SIZE(buf)) buf(nline) = line
  END DO readLoop
  CLOSE (iunit)
END SUBROUTINE ReadLines

END PROGRAM main
