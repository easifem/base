!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing AllocationErr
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

! Test 1: nothing is written when istat is zero
BLOCK
  INTEGER(I4B) :: unitNo
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL AllocationErr(istat=0_I4B, amsg="x", alloc=OPT_ALLOC, &
                     unitno=unitNo, file="a.F90", routine="Foo()", &
                     line=1_I4B)
  CALL OK(CountText(unitNo, "") .EQ. 0, &
          "AllocationErr: istat=0, no output")
  CLOSE (unitNo)
END BLOCK

! Test 2: a failed ALLOCATE is reported
BLOCK
  INTEGER(I4B), ALLOCATABLE :: x(:)
  INTEGER(I4B) :: unitNo
  INTEGER(I4B) :: istat
  CHARACTER(256) :: errmsg

  ! x is already allocated, so the second ALLOCATE fails
  ALLOCATE (x(2))
  ALLOCATE (x(3), stat=istat, errmsg=errmsg)
  CALL OK(istat .NE. 0, "AllocationErr: second ALLOCATE fails")

  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL AllocationErr(istat=istat, amsg="x", alloc=OPT_ALLOC, &
                     unitno=unitNo, file="SomeFile.F90", &
                     routine="Foo()", line=4321_I4B)
  CALL OK(CountText(unitNo, "Allocating Memory: x") .EQ. 1, &
          "AllocationErr: OPT_ALLOC")
  CALL OK(CountText(unitNo, "SomeFile.F90") .EQ. 1, &
          "AllocationErr: file")
  CALL OK(CountText(unitNo, "Foo()") .EQ. 1, "AllocationErr: routine")
  CALL OK(CountText(unitNo, "4321") .EQ. 1, "AllocationErr: line")
  CLOSE (unitNo)
  DEALLOCATE (x)
END BLOCK

! Test 3: a failed DEALLOCATE is reported
BLOCK
  INTEGER(I4B), ALLOCATABLE :: x(:)
  INTEGER(I4B) :: unitNo
  INTEGER(I4B) :: istat
  CHARACTER(256) :: errmsg

  ! x is not allocated, so DEALLOCATE fails
  DEALLOCATE (x, stat=istat, errmsg=errmsg)
  CALL OK(istat .NE. 0, "AllocationErr: DEALLOCATE fails")

  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL AllocationErr(istat=istat, amsg="x   ", alloc=OPT_DEALLOC, &
                     unitno=unitNo, file="a.F90", routine="Foo()", &
                     line=1_I4B)
  CALL OK(CountText(unitNo, "Deallocating Memory: x") .EQ. 1, &
          "AllocationErr: OPT_DEALLOC")
  CALL OK(CountText(unitNo, "Allocating Memory: x") .EQ. 0, &
          "AllocationErr: OPT_DEALLOC is not reported as ALLOCATE")
  CLOSE (unitNo)
END BLOCK

CONTAINS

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
