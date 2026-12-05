!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Display with advance=.FALSE. on several units at once

PROGRAM main
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: setDisplayProfile
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u1, u2, u3, n
CHARACTER(80) :: lines(5)

CALL setDisplayProfile(DisplayProfileTerminal)
OPEN (NEWUNIT=u1, STATUS="SCRATCH", ACTION="READWRITE")
OPEN (NEWUNIT=u2, STATUS="SCRATCH", ACTION="READWRITE")
OPEN (NEWUNIT=u3, STATUS="SCRATCH", ACTION="READWRITE")

! Pending output on u1 and u2. Finishing u1 frees its node, which is
! not the first node of the list. Then u3 searches the list.
CALL Display(msg="a", unitNo=u1, advance=.FALSE.)
CALL Display(msg="b", unitNo=u2, advance=.FALSE.)
CALL Display(msg="a", unitNo=u1)
CALL Display(msg="c", unitNo=u3)
CALL Display(msg="d", unitNo=u2)

! Test 1: unit u1 gets its two items on one line
CALL ReadLines(u1, lines, n)
CALL OK(n .EQ. 1, "u1: one line")
CALL OK(lines(1) .EQ. "a,  a", "u1: text")

! Test 2: unit u2 keeps its pending item
CALL ReadLines(u2, lines, n)
CALL OK(n .EQ. 1, "u2: one line")
CALL OK(lines(1) .EQ. "b,  d", "u2: text")

! Test 3: unit u3 is independent
CALL ReadLines(u3, lines, n)
CALL OK(n .EQ. 1, "u3: one line")
CALL OK(lines(1) .EQ. "c", "u3: text")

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
