!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Items that wait on several units at once
!
! This program writes to three files and then shows each file.
! It only shows the output of `Display`. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: I4B
IMPLICIT NONE

INTEGER(I4B) :: u1, u2, u3

OPEN (NEWUNIT=u1, STATUS="SCRATCH", ACTION="READWRITE")
OPEN (NEWUNIT=u2, STATUS="SCRATCH", ACTION="READWRITE")
OPEN (NEWUNIT=u3, STATUS="SCRATCH", ACTION="READWRITE")

! Each unit keeps its own waiting items
CALL Display(msg="a", unitNo=u1, advance=.FALSE.)
CALL Display(msg="b", unitNo=u2, advance=.FALSE.)
CALL Display(msg="a", unitNo=u1)
CALL Display(msg="c", unitNo=u3)
CALL Display(msg="d", unitNo=u2)

PRINT "(/,A)", "## File 1 got a and a"
CALL Echo(u1)

PRINT "(/,A)", "## File 2 got b and d"
CALL Echo(u2)

PRINT "(/,A)", "## File 3 got c"
CALL Echo(u3)

CONTAINS

! Writes the lines of the file iunit on the screen and closes the file
SUBROUTINE Echo(iunit)
  INTEGER(I4B), INTENT(IN) :: iunit
  CHARACTER(120) :: line, msg
  INTEGER(I4B) :: ios

  REWIND (iunit)
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=msg) line
    IF (ios .NE. 0) EXIT readLoop
    PRINT "(A)", TRIM(line)
  END DO readLoop
  CLOSE (iunit)
END SUBROUTINE Echo

END PROGRAM main
