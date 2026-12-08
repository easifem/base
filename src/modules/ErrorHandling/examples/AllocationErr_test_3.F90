!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Testing AllocationErr prints istat and errmsg
!
! AllocationErr writes to a scratch file. The test reads the file back
! and looks for the text.

PROGRAM main
USE ErrorHandling, ONLY: AllocationErr
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: OPT_ALLOC
USE GlobalData, ONLY: OPT_DEALLOC
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: istat and errmsg of a failed ALLOCATE are written
BLOCK
  INTEGER(I4B), ALLOCATABLE :: x(:)
  INTEGER(I4B) :: unitNo, istat
  CHARACTER(256) :: errmsg

  ! x is already allocated, so the second ALLOCATE fails
  errmsg = ""
  ALLOCATE (x(2))
  ALLOCATE (x(3), stat=istat, errmsg=errmsg)
  CALL OK(istat .NE. 0, "AllocationErr: second ALLOCATE fails")

  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL AllocationErr(istat=istat, amsg="x", alloc=OPT_ALLOC, &
                     unitno=unitNo, file="a.F90", routine="Foo()", &
                     line=1_I4B, errmsg=errmsg)
  CALL OK(CountText(unitNo, "(istat = "//IntText(istat)//")") .EQ. 1, &
          "AllocationErr: istat is written")
  IF (LEN_TRIM(errmsg) .GT. 0) THEN
    CALL OK(CountText(unitNo, TRIM(errmsg)) .EQ. 1, &
            "AllocationErr: errmsg is written")
  END IF
  CLOSE (unitNo)
  DEALLOCATE (x)
END BLOCK

! Test 2: istat is written when errmsg is absent
BLOCK
  INTEGER(I4B) :: unitNo
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL AllocationErr(istat=7_I4B, amsg="y", alloc=OPT_DEALLOC, &
                     unitno=unitNo, file="a.F90", routine="Foo()", &
                     line=1_I4B)
  CALL OK(CountText(unitNo, "Deallocating Memory: y (istat = 7)") &
          .EQ. 1, "AllocationErr: istat without errmsg")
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
