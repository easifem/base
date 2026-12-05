!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Testing fileError prints istat, iomsg and the file name
!
! fileError writes to a scratch file. The test reads the file back and
! looks for the text.

PROGRAM main
USE ErrorHandling, ONLY: fileError
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: OPT_OPEN
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: istat and iomsg of a failed OPEN are written
BLOCK
  INTEGER(I4B) :: unitNo, iunit, istat
  CHARACTER(256) :: iomsg

  iomsg = ""
  OPEN (newunit=iunit, file="missing_fileError_test_2.txt", &
        status="old", action="read", iostat=istat, iomsg=iomsg)
  CALL OK(istat .NE. 0, "fileError: OPEN of a missing file fails")

  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL fileError(istat=istat, filename="missing_fileError_test_2.txt", &
                 flg=OPT_OPEN, unitno=unitNo, file="a.F90", &
                 routine="Foo()", line=1_I4B, iomsg=iomsg)
  CALL OK(CountText(unitNo, "(istat = "//IntText(istat)//")") .EQ. 1, &
          "fileError: istat is written")
  IF (LEN_TRIM(iomsg) .GT. 0) THEN
    CALL OK(CountText(unitNo, TRIM(iomsg)) .EQ. 1, &
            "fileError: iomsg is written")
  END IF
  CLOSE (unitNo)
END BLOCK

! Test 2: istat is written when iomsg is absent
BLOCK
  INTEGER(I4B) :: unitNo
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL fileError(istat=29_I4B, filename="data.txt", flg=OPT_OPEN, &
                 unitno=unitNo, file="a.F90", routine="Foo()", line=1_I4B)
  CALL OK(CountText(unitNo, "Opening file: data.txt (istat = 29)") &
          .EQ. 1, "fileError: istat without iomsg")
  CLOSE (unitNo)
END BLOCK

! Test 3: an unknown flag keeps the file name
BLOCK
  INTEGER(I4B) :: unitNo
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL fileError(istat=2_I4B, filename="data.txt", flg=100_I4B, &
                 unitno=unitNo, file="a.F90", routine="Foo()", line=1_I4B)
  CALL OK(CountText(unitNo, "data.txt") .EQ. 1, &
          "fileError: unknown flag, file name is written")
  CLOSE (unitNo)
END BLOCK

CONTAINS

!> Returns an integer as text without blanks.
FUNCTION IntText(i) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: i
  !! integer to convert
  CHARACTER(:), ALLOCATABLE :: ans
  !! text of i
  CHARACTER(32) :: buf

  WRITE (buf, "(I0)") i
  ans = TRIM(buf)
END FUNCTION IntText

!> Returns the number of lines of the file on fileUnit that contain txt.
FUNCTION CountText(fileUnit, txt) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: fileUnit
  !! unit of an open scratch file
  CHARACTER(*), INTENT(IN) :: txt
  !! text to look for
  INTEGER(I4B) :: ans
  !! number of lines that contain txt
  CHARACTER(512) :: line, iomsg
  INTEGER(I4B) :: ios

  ans = 0
  REWIND (fileUnit)
  readLoop: DO
    READ (fileUnit, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (INDEX(line, txt) .GT. 0) ans = ans + 1
  END DO readLoop
END FUNCTION CountText

END PROGRAM main
