!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Testing AllocationErr with the arguments given by position
!
! The optional unitno comes after file, routine and line, as in
! Errormsg. AllocationErr writes to a scratch file. The test reads the
! file back and looks for the text.

PROGRAM main
USE ErrorHandling, ONLY: AllocationErr
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: OPT_ALLOC
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: unitNo

OPEN (newunit=unitNo, status="scratch", action="readwrite")
CALL AllocationErr(1_I4B, "x", OPT_ALLOC, "a.F90", "Foo()", 1_I4B, &
                   unitNo)
CALL OK(CountText(unitNo, "Allocating Memory: x") .EQ. 1, &
        "AllocationErr: unitno is the seventh argument")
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
