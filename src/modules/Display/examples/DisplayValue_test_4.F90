!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: DisplayValue cuts sep and zeroas longer than 9 characters

PROGRAM main
USE Display_Method, ONLY: DisplayValue
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, n
CHARACTER(80) :: lines(5)

! Test 1: a separator of 11 characters keeps its first 9
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue("v = ", [1_I4B, 2_I4B], orient="row", sep=" <-------> ", &
                  unit=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 1, "long sep: one line")
CALL OK(lines(1) .EQ. "v = 1 <-------2", "long sep: text")

! Test 2: a zeroas of 14 characters keeps its first 9
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DisplayValue("v = ", [0_I4B], zeroas="zero-zero-zero", unit=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 1, "long zeroas: one line")
CALL OK(lines(1) .EQ. "v = zero-zero", "long zeroas: text")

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
