!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: BlankLines writes blank lines

PROGRAM main
USE Display_Method, ONLY: BlankLines
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, n
LOGICAL :: isblank

! Test 1: without NOL the first call writes one line
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL BlankLines(unitNo=u)
CALL CountLines(u, n, isblank)
CALL OK(n .EQ. 1, "default: one line")
CALL OK(isblank, "default: line is blank")

! Test 2: NOL lines
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL BlankLines(unitNo=u, NOL=3)
CALL CountLines(u, n, isblank)
CALL OK(n .EQ. 3, "NOL=3: three lines")
CALL OK(isblank, "NOL=3: lines are blank")

! Test 3: NOL=0 writes nothing
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL BlankLines(unitNo=u, NOL=0)
CALL CountLines(u, n, isblank)
CALL OK(n .EQ. 0, "NOL=0: no line")

CONTAINS

! Counts the lines of u, checks that they are blank, and closes u
SUBROUTINE CountLines(u, n, isblank)
  INTEGER(I4B), INTENT(IN) :: u
  INTEGER(I4B), INTENT(OUT) :: n
  LOGICAL, INTENT(OUT) :: isblank
  CHARACTER(80) :: buffer
  INTEGER :: ios

  REWIND (u)
  n = 0
  isblank = .TRUE.
  DO
    READ (u, "(A)", IOSTAT=ios) buffer
    IF (ios .NE. 0) EXIT
    n = n + 1
    isblank = isblank .AND. buffer .EQ. ""
  END DO
  CLOSE (u)
END SUBROUTINE CountLines

END PROGRAM main
