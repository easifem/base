!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Display a MultiIndices_ on the screen and in a file

PROGRAM main
USE BaseType, ONLY: MultiIndices_
USE GlobalData, ONLY: I4B
USE MultiIndices_Method, ONLY: Display
USE MultiIndices_Method, ONLY: MultiIndices
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(MultiIndices_) :: obj

obj = MultiIndices(n=4, d=2)

! Test 1: Display to stdout
BLOCK
  CALL Display(obj, msg="MultiIndices: ")
  CALL OK(.TRUE., "Display: stdout")
END BLOCK

! Test 2: Display to a file writes the message, n and d
BLOCK
  INTEGER(I4B) :: unitNo, ios
  CHARACTER(256) :: line, iomsg
  LOGICAL :: hasMsg, hasN, hasD

  hasMsg = .FALSE.
  hasN = .FALSE.
  hasD = .FALSE.

  OPEN (newunit=unitNo, status="SCRATCH", action="READWRITE")
  CALL Display(obj, msg="MyIndices", unitNo=unitNo)
  REWIND (unitNo)
  readLines: DO
    READ (unitNo, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLines
    IF (INDEX(line, "MyIndices") .GT. 0) hasMsg = .TRUE.
    IF (INDEX(line, "n =") .GT. 0) hasN = INDEX(line, "4") .GT. 0
    IF (INDEX(line, "d =") .GT. 0) hasD = INDEX(line, "2") .GT. 0
  END DO readLines
  CLOSE (unitNo)

  CALL OK(hasMsg, "Display: unitNo, message")
  CALL OK(hasN, "Display: unitNo, n")
  CALL OK(hasD, "Display: unitNo, d")
END BLOCK

END PROGRAM main
