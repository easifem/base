!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: setDisplayProfile changes the settings used by Display

PROGRAM main
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: DisplayProfilePrint
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: setDisplayProfile
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, n
CHARACTER(120) :: lines(10)

! The first call of Display sets the default profile. So call it once
! before changing the profile.
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(msg="first call", unitNo=u)
CALL ReadLines(u, lines, n)

! Test 1: digmax sets the number of significant digits
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL setDisplayProfile(DisplayProfileTerminal, digmax=3)
CALL Display(val=1.5_DFP, msg="x=", unitNo=u)
CALL ReadLines(u, lines, n)
CALL OK(lines(1) .EQ. "x=1.50", "digmax")

! Test 2: zeroas replaces zeros
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL setDisplayProfile(DisplayProfilePrint, zeroas=".")
CALL Display(val=0_I4B, msg="n=", unitNo=u)
CALL Display(val=5_I4B, msg="n=", unitNo=u)
CALL ReadLines(u, lines, n)
CALL OK(lines(1) .EQ. "n=.", "zeroas: zero")
CALL OK(lines(2) .EQ. "n=5", "zeroas: nonzero")

! Test 3: matsep separates items on the same line
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL setDisplayProfile(DisplayProfileTerminal, matsep=" / ")
CALL Display(msg="a", unitNo=u, advance=.FALSE.)
CALL Display(msg="b", unitNo=u)
CALL ReadLines(u, lines, n)
CALL OK(lines(1) .EQ. "a / b", "matsep")

! Test 4: sep separates columns, style places the message
BLOCK
  INTEGER(I4B) :: vec(3)

  vec = [1, 2, 3]
  OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
  CALL setDisplayProfile(DisplayProfileTerminal, sep=" | ", style="LEFT")
  CALL Display(val=vec, msg="v=", unitNo=u, orient="row")
  CALL ReadLines(u, lines, n)
  CALL OK(n .EQ. 1, "style LEFT: one line")
  CALL OK(lines(1) .EQ. "v=1 | 2 | 3", "sep and style")
END BLOCK

! Test 5: a profile without options resets the earlier options
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL setDisplayProfile(DisplayProfilePrint)
CALL Display(val=1.5_DFP, msg="x=", unitNo=u)
CALL Display(val=0_I4B, msg="n=", unitNo=u)
CALL ReadLines(u, lines, n)
CALL OK(lines(1) .EQ. "x=1.50000", "reset: digmax")
CALL OK(lines(2) .EQ. "n=0", "reset: zeroas")

CONTAINS

! Reads all lines of u and closes it
SUBROUTINE ReadLines(u, lines, n)
  INTEGER(I4B), INTENT(IN) :: u
  CHARACTER(*), INTENT(OUT) :: lines(:)
  INTEGER(I4B), INTENT(OUT) :: n
  CHARACTER(LEN(lines)) :: buffer
  INTEGER :: ios

  REWIND (u)
  lines = ""
  n = 0
  DO
    READ (u, "(A)", IOSTAT=ios) buffer
    IF (ios .NE. 0) EXIT
    n = n + 1
    IF (n .LE. SIZE(lines)) lines(n) = buffer
  END DO
  CLOSE (u)
END SUBROUTINE ReadLines

END PROGRAM main
