!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: DisplayValue with width 0 and a scale factor, such as 1PF0.3

PROGRAM main
USE Display_Method, ONLY: DisplayValue
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, n
REAL(REAL64) :: x(2)
COMPLEX(REAL64) :: z(1)
CHARACTER(80) :: lines(5)

x = [1.5_REAL64, 22.25_REAL64]
z = [(1.5_REAL64, -2.5_REAL64)]

! Test 1: the scale factor 1P multiplies the values by 10
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue("v = ", x, fmt="1PF0.3", unit=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 2, "1PF0.3: two lines")
CALL OK(lines(1) .EQ. "v =  15.000", "1PF0.3: first entry")
CALL OK(lines(2) .EQ. "    222.500", "1PF0.3: second entry")

! Test 2: a large scale factor needs a wider field
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue("v = ", -x, fmt="3PF0.1", unit=u)
CALL ReadLines(u, lines, n)
CALL OK(lines(1) .EQ. "v =  -1500.0", "3PF0.1: first entry")
CALL OK(lines(2) .EQ. "    -22250.0", "3PF0.1: second entry")

! Test 3: single precision
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue("v = ", REAL(-x, REAL32), fmt="3PF0.1", unit=u)
CALL ReadLines(u, lines, n)
CALL OK(lines(2) .EQ. "    -22250.0", "Real32, 3PF0.1")

! Test 4: complex values
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue("z = ", z, fmt="4PF0.1", unit=u)
CALL ReadLines(u, lines, n)
CALL OK(lines(1) .EQ. "z = 15000.0 - 25000.0i", "complex, 4PF0.1")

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
