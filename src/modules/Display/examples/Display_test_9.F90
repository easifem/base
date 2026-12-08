!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Long vectors and matrices are shortened on stdout only
!
! On stdout the vector shows 1 2 3 4 ... 17 18 19 20, and the matrix
! shows its four 4 by 4 corner blocks. A file gets every entry.

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: stdout
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, n, ii
INTEGER(I4B) :: vec(20), mat(10, 10)
CHARACTER(80) :: lines(30)

vec = [(ii, ii=1, 20)]
mat = RESHAPE([(ii, ii=1, 100)], [10, 10])

! Visual check: shortened form on stdout
CALL Display(val=vec, msg="vec on stdout", unitNo=stdout, orient="row")
CALL Display(val=mat, msg="mat on stdout", unitNo=stdout)

! A file gets every entry
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(val=vec, msg="v", unitNo=u)
CALL ReadLines(u, lines, n)

! Test 1: one line for the message, one blank line and 20 entries
CALL OK(n .EQ. 22, "file: every entry")
CALL OK(lines(22) .EQ. "20", "file: last entry")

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
