!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: BlankLines without NOL writes one line after any earlier call

PROGRAM main
USE Display_Method, ONLY: BlankLines
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, n

! Test 1: a call with NOL=3 does not change the default of the next call
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL BlankLines(unitNo=u, NOL=3)
CALL BlankLines(unitNo=u)
CALL CountLines(u, n)
CALL OK(n .EQ. 4, "NOL=3 then default: four lines")

! Test 2: a call with NOL=0 does not change the default of the next call
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL BlankLines(unitNo=u, NOL=0)
CALL BlankLines(unitNo=u)
CALL CountLines(u, n)
CALL OK(n .EQ. 1, "NOL=0 then default: one line")

CONTAINS

! Counts the lines of u and closes u
SUBROUTINE CountLines(iunit, nline)
  INTEGER(I4B), INTENT(IN) :: iunit
  INTEGER(I4B), INTENT(OUT) :: nline
  CHARACTER(80) :: buffer, msg
  INTEGER :: ios

  REWIND (iunit)
  nline = 0
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=msg) buffer
    IF (ios .NE. 0) EXIT readLoop
    nline = nline + 1
  END DO readLoop
  CLOSE (iunit)
END SUBROUTINE CountLines

END PROGRAM main
