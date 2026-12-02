!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing Warningmsg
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
CALL Warningmsg(msg="nothing to do", file="SomeFile.F90", &
                routine="SomeRoutine()", line=4321_I4B, unitno=unitNo)

! Test 1: the location of the warning is written
BLOCK
  CALL OK(CountText(unitNo, "WARNING :: In file ::") .EQ. 1, &
          "Warningmsg: label")
  CALL OK(CountText(unitNo, "SomeFile.F90") .EQ. 1, "Warningmsg: file")
  CALL OK(CountText(unitNo, "4321") .EQ. 1, "Warningmsg: line")
  CALL OK(CountText(unitNo, "SomeRoutine()") .EQ. 1, &
          "Warningmsg: routine")
END BLOCK

! Test 2: the message is written once, between two dash lines
BLOCK
  CALL OK(CountText(unitNo, "nothing to do") .EQ. 1, "Warningmsg: msg")
  CALL OK(CountText(unitNo, "----------") .EQ. 2, &
          "Warningmsg: dash lines")
END BLOCK

! Test 3: a warning is not labelled as an error
BLOCK
  CALL OK(CountText(unitNo, "ERROR") .EQ. 0, "Warningmsg: not an error")
END BLOCK

CLOSE (unitNo)

! Test 4: trailing blanks of routine are dropped
BLOCK
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL Warningmsg(msg="msg", file="a.F90", routine="Foo()     ", &
                  line=1_I4B, unitno=unitNo)
  CALL OK(CountText(unitNo, "Foo() with following message") .EQ. 1, &
          "Warningmsg: routine is trimmed")
  CLOSE (unitNo)
END BLOCK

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
