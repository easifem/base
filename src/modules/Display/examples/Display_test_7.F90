!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: advance of Display for logicals and strings

PROGRAM main
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: setDisplayProfile
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, n
CHARACTER(80) :: lines(10)

OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")

! A logical with advance="no" stays on the line
CALL Display(val=.TRUE._LGT, msg="a:", unitNo=u, advance="no")
CALL Display(val=1_I4B, msg="b=", unitNo=u)

! A logical with advance="double" adds an empty line
CALL Display(val=.FALSE._LGT, msg="c:", unitNo=u, advance="double")

! A string without advance uses the advance of the profile
CALL setDisplayProfile(DisplayProfileTerminal, advance="NO")
CALL Display(msg="x", unitNo=u)
CALL Display(msg="y", unitNo=u, advance=.TRUE.)
CALL setDisplayProfile(DisplayProfileTerminal)

CALL ReadLines(u, lines, n)

! Test 1: lower case "no" keeps the logical on the line
CALL OK(lines(1) .EQ. "a: TRUE,  b=1", "logical: advance no")

! Test 2: "double" is not the same as "yes"
CALL OK(lines(2) .EQ. "c: FALSE", "logical: value")
CALL OK(lines(3) .EQ. "", "logical: advance double")

! Test 3: the string uses advance of the profile
CALL OK(lines(4) .EQ. "x,  y", "string: profile advance")
CALL OK(n .EQ. 4, "four lines")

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
