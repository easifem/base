!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: DisplayValue of strings with a shorter or longer fmt

PROGRAM main
USE Display_Method, ONLY: DisplayValue
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, n
CHARACTER(80) :: lines(5)

! Test 1: A3 keeps the leftmost 3 characters
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue(title="t = ", x=["abcdef"], fmt="A3", unit=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 1, "short fmt: one line")
CALL OK(lines(1) .EQ. "t = abc", "short fmt: text")

! Test 2: A3 on a matrix with two rows and two columns
BLOCK
  CHARACTER(5) :: mat(2, 2)

  mat = RESHAPE(["abcde", "fghij", "klmno", "pqrst"], [2, 2])
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL DisplayValue(title="", x=mat, fmt="A3", unit=u)
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 2, "short fmt matrix: two lines")
  CALL OK(lines(1) .EQ. "abc  klm", "short fmt matrix: first row")
  CALL OK(lines(2) .EQ. "fgh  pqr", "short fmt matrix: second row")
END BLOCK

! Test 3: A6 on a string of length 3 pads on the left
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue(title="t = ", x=["abc"], fmt="A6", unit=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 1, "long fmt: one line")
CALL OK(lines(1) .EQ. "t =    abc", "long fmt: text")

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
