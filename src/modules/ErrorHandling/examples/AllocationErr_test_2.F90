!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Testing AllocationErr with an unknown alloc flag
!
! AllocationErr writes to a scratch file. The test reads the file back
! and looks for the text. The flag 3 is neither OPT_ALLOC nor
! OPT_DEALLOC.

PROGRAM main
USE ErrorHandling, ONLY: AllocationErr
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: unitNo

OPEN (newunit=unitNo, status="scratch", action="readwrite")
CALL AllocationErr(istat=1_I4B, amsg="myArray", alloc=3_I4B, &
                   unitno=unitNo, file="a.F90", routine="Foo()", &
                   line=1_I4B)
CALL OK(CountText(unitNo, "myArray") .EQ. 1, &
        "AllocationErr: unknown flag, amsg is printed")
CALL OK(CountText(unitNo, "Unknown alloc flag") .EQ. 1, &
        "AllocationErr: unknown flag is reported")
CALL OK(CountText(unitNo, "Allocating Memory") .EQ. 0, &
        "AllocationErr: unknown flag is not reported as ALLOCATE")
CLOSE (unitNo)

CONTAINS

!> Returns the number of lines of the file on fileUnit that contain txt.
FUNCTION CountText(fileUnit, txt) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: fileUnit
  !! unit of an open scratch file
  CHARACTER(*), INTENT(IN) :: txt
  !! text to look for
  INTEGER(I4B) :: ans
  !! number of lines that contain txt
  CHARACTER(256) :: line, iomsg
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
