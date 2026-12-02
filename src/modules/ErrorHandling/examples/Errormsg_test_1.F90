!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing Errormsg
!
! Errormsg writes to a scratch file. The test reads the file back and
! looks for the text.

PROGRAM main
USE ErrorHandling, ONLY: Errormsg
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: unitNo

OPEN (newunit=unitNo, status="scratch", action="readwrite")
CALL Errormsg(msg="size mismatch", file="SomeFile.F90", &
              routine="SomeRoutine()", line=4321_I4B, unitno=unitNo)

! Test 1: the location of the error is written
BLOCK
  CALL OK(CountText(unitNo, "ERROR :: In file ::") .EQ. 1, &
          "Errormsg: label")
  CALL OK(CountText(unitNo, "SomeFile.F90") .EQ. 1, "Errormsg: file")
  CALL OK(CountText(unitNo, "4321") .EQ. 1, "Errormsg: line")
  CALL OK(CountText(unitNo, "SomeRoutine()") .EQ. 1, "Errormsg: routine")
END BLOCK

! Test 2: the message is written once, between two dash lines
BLOCK
  CALL OK(CountText(unitNo, "size mismatch") .EQ. 1, "Errormsg: msg")
  CALL OK(CountText(unitNo, "----------") .EQ. 2, "Errormsg: dash lines")
  CALL OK(FindText(unitNo, "size mismatch") .GT. &
          FindText(unitNo, "----------"), &
          "Errormsg: msg comes after the first dash line")
END BLOCK

! Test 3: an error is not labelled as a warning
BLOCK
  CALL OK(CountText(unitNo, "WARNING") .EQ. 0, "Errormsg: not a warning")
END BLOCK

CLOSE (unitNo)

! Test 4: trailing blanks of routine are dropped
BLOCK
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL Errormsg(msg="msg", file="a.F90", routine="Foo()     ", &
                line=1_I4B, unitno=unitNo)
  CALL OK(CountText(unitNo, "Foo() with following message") .EQ. 1, &
          "Errormsg: routine is trimmed")
  CLOSE (unitNo)
END BLOCK

! Test 5: two calls on the same unit write two reports
BLOCK
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL Errormsg(msg="first", file="a.F90", routine="Foo()", &
                line=1_I4B, unitno=unitNo)
  CALL Errormsg(msg="second", file="a.F90", routine="Foo()", &
                line=2_I4B, unitno=unitNo)
  CALL OK(CountText(unitNo, "ERROR :: In file ::") .EQ. 2, &
          "Errormsg: two reports")
  CALL OK(FindText(unitNo, "second") .GT. FindText(unitNo, "first"), &
          "Errormsg: reports are in the order of the calls")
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

!> Returns the first line number that contains txt, 0 if there is none
FUNCTION FindText(iunit, txt) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: iunit
  !! unit of an open scratch file
  CHARACTER(*), INTENT(IN) :: txt
  !! text to look for
  INTEGER(I4B) :: ans
  !! line number of the first match
  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: ios, ii

  ans = 0
  ii = 0
  REWIND (iunit)
  readLoop: DO
    READ (iunit, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    ii = ii + 1
    IF (INDEX(line, txt) .GT. 0) THEN
      ans = ii
      EXIT readLoop
    END IF
  END DO readLoop
END FUNCTION FindText

END PROGRAM main
