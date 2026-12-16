!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: DisplayValue trims common blanks of character items without a shift

PROGRAM main
USE Display_Method, ONLY: DisplayValue
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, n
CHARACTER(80) :: lines(5)

! Test 1: a scalar with a trailing blank
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue(title="", x="hello ", trim="yes", unit=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 1, "scalar: one line")
CALL OK(lines(1) .EQ. "hello", "scalar: text")

! Test 2: a vector whose items share a leading blank
BLOCK
  CHARACTER(3) :: vec(2)

  vec = [" ab", " cd"]
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL DisplayValue(title="", x=vec, trim="yes", unit=u)
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 2, "vector: two lines")
  CALL OK(lines(1) .EQ. "ab", "vector: first item")
  CALL OK(lines(2) .EQ. "cd", "vector: second item")
END BLOCK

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
