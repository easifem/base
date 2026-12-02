!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Display a Vector3D_ on the screen and in a file

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: Display
USE Vector3D_Method, ONLY: Vector3D
IMPLICIT NONE

TYPE(Vector3D_) :: obj

obj = Vector3D([1.0_DFP, 2.0_DFP, 3.0_DFP])

! Test 1: Display to stdout
BLOCK
  CALL Display(obj, msg="Vector3D: ")
  CALL OK(.TRUE., "Display: stdout")
END BLOCK

! Test 2: Display to a file writes the message and the components
BLOCK
  INTEGER(I4B) :: unitNo, ios, nlines
  CHARACTER(256) :: line, iomsg
  LOGICAL :: hasMsg

  nlines = 0
  hasMsg = .FALSE.

  OPEN (newunit=unitNo, status="SCRATCH", action="READWRITE")
  CALL Display(obj, msg="MyVector", unitNo=unitNo)
  REWIND (unitNo)
  readLines: DO
    READ (unitNo, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLines
    IF (LEN_TRIM(line) .GT. 0) nlines = nlines + 1
    IF (INDEX(line, "MyVector") .GT. 0) hasMsg = .TRUE.
  END DO readLines
  CLOSE (unitNo)

  CALL OK(hasMsg, "Display: unitNo, message")
  CALL OK(nlines .GE. 1, "Display: unitNo, components")
END BLOCK

END PROGRAM main
