!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Display of a string value keeps the blanks at the end of msg

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, n
CHARACTER(80) :: lines(10)

OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")

CALL Display(val="beam", msg="name = ", unitNo=u)
CALL Display(val=42_I4B, msg="n = ", unitNo=u)
CALL Display(val="beam  ", msg="name=", unitNo=u)

CALL ReadLines(u, lines, n)

! Test 1: the blank at the end of msg stays, like for scalars
CALL OK(lines(1) .EQ. "name = beam", "string: msg keeps blanks")
CALL OK(lines(2) .EQ. "n = 42", "scalar: msg keeps blanks")

! Test 2: the blanks at the end of val are dropped
CALL OK(lines(3) .EQ. "name=beam", "string: val trimmed")
CALL OK(n .EQ. 3, "three lines")

CONTAINS

! Reads all lines of iunit and closes it
SUBROUTINE ReadLines(iunit, buf, nline)
  INTEGER(I4B), INTENT(IN) :: iunit
  CHARACTER(80), INTENT(OUT) :: buf(:)
  INTEGER(I4B), INTENT(OUT) :: nline
  CHARACTER(80) :: line, msg
  INTEGER :: ios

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
