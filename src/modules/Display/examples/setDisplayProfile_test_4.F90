!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Display uses unit and orient of setDisplayProfile

PROGRAM main
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: setDisplayProfile
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, u2, n
CHARACTER(80) :: lines(10)
INTEGER(I4B) :: vec(3)

vec = [10, 20, 30]
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
OPEN (NEWUNIT=u2, STATUS="SCRATCH", ACTION="READWRITE")

CALL Display(msg="first call", unitNo=u2)
CALL setDisplayProfile(DisplayProfileTerminal, orient="ROW", unit=u)

! Without unitNo and orient, Display uses the profile
CALL Display(val=vec, msg="v")
CALL Display(val=7_I4B, msg="n=")
CALL Display(msg="text")

! orient and unitNo of the call win over the profile
CALL Display(val=vec, msg="w", unitNo=u2, orient="col")

CALL setDisplayProfile(DisplayProfileTerminal)

! Test 1: the vector is a row on unit u
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 5, "profile: five lines")
! The UNDERLINE style centres the title over the vector
CALL OK(ADJUSTL(lines(1)) .EQ. "v", "profile: message")
CALL OK(lines(3) .EQ. "10  20  30", "profile: row")

! Test 2: a scalar and a string go to unit u too
CALL OK(lines(4) .EQ. "n=7", "profile: scalar")
CALL OK(lines(5) .EQ. "text", "profile: string")

! Test 3: the arguments of the call win
CALL ReadLines(u2, lines, n)
CALL OK(n .EQ. 6, "arguments: six lines")
CALL OK(ADJUSTL(lines(2)) .EQ. "w", "arguments: message")
CALL OK(lines(4) .EQ. "10", "arguments: column")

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
