!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Testing Warningmsg uses the same labels as Errormsg
!
! Warningmsg writes to a scratch file. The test reads the file back and
! looks for the text.

PROGRAM main
USE ErrorHandling, ONLY: Warningmsg
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: unitNo

OPEN (newunit=unitNo, status="scratch", action="readwrite")
CALL Warningmsg(msg="msg", file="a.F90", routine="Foo()", line=17_I4B, &
                unitno=unitNo)
CALL OK(CountText(unitNo, "WARNING :: In file :: a.F90") .EQ. 1, &
        "Warningmsg: blank between file label and file")
CALL OK(CountText(unitNo, "at line number :: 17") .EQ. 1, &
        "Warningmsg: same line label as Errormsg")
CLOSE (unitNo)

CONTAINS

!> Returns the number of lines of the file on iunit that contain txt
FUNCTION CountText(iunit, txt) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: iunit
  !! unit of an open scratch file
  CHARACTER(*), INTENT(IN) :: txt
  !! text to look for
  INTEGER(I4B) :: ans
  !! number of lines that contain txt
  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: ios

  ans = 0
  REWIND (iunit)
  readLoop: DO
    READ (iunit, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (INDEX(line, txt) .GT. 0) ans = ans + 1
  END DO readLoop
END FUNCTION CountText

END PROGRAM main
