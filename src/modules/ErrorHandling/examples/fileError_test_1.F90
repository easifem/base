!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing fileError
!
! fileError writes to a scratch file. The test reads the file back and
! looks for the text.

PROGRAM main
USE ErrorHandling, ONLY: fileError
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: OPT_CLOSE
USE GlobalData, ONLY: OPT_OPEN
USE GlobalData, ONLY: OPT_READ
USE GlobalData, ONLY: OPT_WRITE
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: nothing is written when istat is zero
BLOCK
  INTEGER(I4B) :: unitNo
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL fileError(istat=0_I4B, filename="data.txt", flg=OPT_OPEN, &
                 unitno=unitNo, file="a.F90", routine="Foo()", line=1_I4B)
  CALL OK(CountText(unitNo, "") .EQ. 0, "fileError: istat=0, no output")
  CLOSE (unitNo)
END BLOCK

! Test 2: the operation and the file name are written for each flag
BLOCK
  CALL CheckFlag(OPT_OPEN, "Opening file: data.txt", "OPT_OPEN")
  CALL CheckFlag(OPT_READ, "Reading from: data.txt", "OPT_READ")
  CALL CheckFlag(OPT_WRITE, "Writing to file: data.txt", "OPT_WRITE")
  CALL CheckFlag(OPT_CLOSE, "Closing file: data.txt", "OPT_CLOSE")
END BLOCK

! Test 3: the source location is written
BLOCK
  INTEGER(I4B) :: unitNo
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL fileError(istat=2_I4B, filename="data.txt", flg=OPT_READ, &
                 unitno=unitNo, file="SomeFile.F90", routine="Foo()", &
                 line=4321_I4B)
  CALL OK(CountText(unitNo, "ERROR :: In file ::") .EQ. 1, &
          "fileError: label")
  CALL OK(CountText(unitNo, "SomeFile.F90") .EQ. 1, "fileError: file")
  CALL OK(CountText(unitNo, "Foo()") .EQ. 1, "fileError: routine")
  CALL OK(CountText(unitNo, "4321") .EQ. 1, "fileError: line")
  CLOSE (unitNo)
END BLOCK

! Test 4: a negative istat (end of file) is an error too
BLOCK
  INTEGER(I4B) :: unitNo
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL fileError(istat=-1_I4B, filename="data.txt", flg=OPT_READ, &
                 unitno=unitNo, file="a.F90", routine="Foo()", line=1_I4B)
  CALL OK(CountText(unitNo, "Reading from: data.txt") .EQ. 1, &
          "fileError: negative istat")
  CLOSE (unitNo)
END BLOCK

! Test 5: an unknown flag is reported
BLOCK
  INTEGER(I4B) :: unitNo
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL fileError(istat=2_I4B, filename="data.txt", flg=100_I4B, &
                 unitno=unitNo, file="a.F90", routine="Foo()", line=1_I4B)
  CALL OK(CountText(unitNo, "Invalid error flag") .EQ. 1, &
          "fileError: unknown flag")
  CLOSE (unitNo)
END BLOCK

CONTAINS

!> Checks the message written for a flag
SUBROUTINE CheckFlag(flg, txt, label)
  INTEGER(I4B), INTENT(IN) :: flg
  !! flag passed to fileError
  CHARACTER(*), INTENT(IN) :: txt
  !! expected text
  CHARACTER(*), INTENT(IN) :: label
  !! label of the check
  INTEGER(I4B) :: unitNo

  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL fileError(istat=2_I4B, filename="data.txt   ", flg=flg, &
                 unitno=unitNo, file="a.F90", routine="Foo()", line=1_I4B)
  CALL OK(CountText(unitNo, txt) .EQ. 1, "fileError: "//label)
  CLOSE (unitNo)
END SUBROUTINE CheckFlag

!> Returns the number of lines of the file on unitNo that contain txt.
! All lines are counted when txt is empty.
FUNCTION CountText(unitNo, txt) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unitNo
  !! unit of an open scratch file
  CHARACTER(*), INTENT(IN) :: txt
  !! text to look for
  INTEGER(I4B) :: ans
  !! number of lines that contain txt
  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: ios

  ans = 0
  REWIND (unitNo)
  readLoop: DO
    READ (unitNo, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (INDEX(line, txt) .GT. 0) ans = ans + 1
  END DO readLoop
END FUNCTION CountText

END PROGRAM main
