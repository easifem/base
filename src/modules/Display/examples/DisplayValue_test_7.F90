!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: DisplayValue of blank strings, and of trimmed strings with a fmt

PROGRAM main
USE Display_Method, ONLY: DisplayValue
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, n
CHARACTER(3) :: vec(2), mat(2, 3)
CHARACTER(80) :: lines(5)

! Test 1: a short format keeps the first characters, with trimming too
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue("t = ", ["abcdef"], fmt="A3", trim="yes", unit=u)
CALL DisplayValue("t = ", ["  cdef"], fmt="A3", trim="yes", unit=u)
CALL DisplayValue("t = ", ["abcdef"], fmt="A8", trim="yes", unit=u)
CALL ReadLines(u, lines, n)
CALL OK(lines(1) .EQ. "t = abc", "A3, trim")
CALL OK(lines(2) .EQ. "t = c", "A3, trim, blanks on the left")
CALL OK(lines(3) .EQ. "t = abcdef", "A8, trim")

! Test 2: a blank column between two others
mat(:, 1) = ["abc", "d  "]
mat(:, 2) = ""
mat(:, 3) = ["xyz", "u  "]
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue("m = ", mat, sep="|", unit=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 2, "blank column: two lines")
CALL OK(lines(1) .EQ. "m = abc||xyz", "blank column: first row")
CALL OK(lines(2) .EQ. "    d  ||u", "blank column: second row")

! Test 3: a blank first column, and a column with one blank entry
mat(:, 1) = ""
mat(1, 2) = "q"
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue("m = ", mat, sep="|", unit=u)
CALL ReadLines(u, lines, n)
CALL OK(lines(1) .EQ. "m = |q|xyz", "blank first column: first row")
CALL OK(lines(2) .EQ. "    | |u", "blank first column: second row")

! Test 4: blank strings only
vec = ""
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue("b = ", vec, unit=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 2, "blank vector: two lines")
CALL OK(lines(1) .EQ. "b =", "blank vector: title")
CALL OK(lines(2) .EQ. "", "blank vector: second line")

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
