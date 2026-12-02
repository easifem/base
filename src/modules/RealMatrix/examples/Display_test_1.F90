!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Display of RealMatrix_ and of a vector of RealMatrix_

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: Display
USE RealMatrix_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Display of one matrix writes to the given unit
BLOCK
  TYPE(RealMatrix_) :: obj
  INTEGER(I4B) :: unitno
  CALL Initiate(obj, [2_I4B, 2_I4B])
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL Display(obj, "obj = ", unitno=unitno)
  CALL OK(CountLines(unitno) .GT. 0, "Display1: writes output")
  CLOSE (unitno)
END BLOCK

! Test 2: Display of a vector of matrices writes to the given unit
BLOCK
  TYPE(RealMatrix_) :: obj(2)
  INTEGER(I4B) :: unitno
  CALL Initiate(obj, [2_I4B, 2_I4B])
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL Display(obj, "obj", unitno=unitno)
  CALL OK(CountLines(unitno) .GT. 1, &
          "Display2: writes output for each matrix")
  CLOSE (unitno)
END BLOCK

CONTAINS

! Count the lines written to unitno
FUNCTION CountLines(unitno) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unitno
  INTEGER(I4B) :: ans
  INTEGER(I4B) :: ios
  CHARACTER(256) :: line, msg

  REWIND (unitno)
  ans = 0
  readloop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=msg) line
    IF (ios .NE. 0) EXIT readloop
    ans = ans + 1
  END DO readloop
END FUNCTION CountLines

END PROGRAM main
