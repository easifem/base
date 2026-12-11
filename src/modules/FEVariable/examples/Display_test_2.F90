!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Display a FEVariable that is not initiated

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE FEVariable_Method, ONLY: Display
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Display writes UNKNOWN for an unset rank and defineOn
BLOCK
  TYPE(FEVariable_) :: obj
  INTEGER(I4B) :: unitNo, ios
  CHARACTER(256) :: line, msg
  LOGICAL(LGT) :: hasRank, hasDefineOn

  OPEN (newunit=unitNo, status="SCRATCH", action="READWRITE")
  CALL Display(obj, "my variable", unitNo=unitNo)
  REWIND (unitNo)

  hasRank = .FALSE.
  hasDefineOn = .FALSE.
  readLoop: DO
    READ (unitNo, '(A)', iostat=ios, iomsg=msg) line
    IF (ios .NE. 0) EXIT readLoop
    hasRank = hasRank .OR. INDEX(line, "rank: UNKNOWN") .GT. 0
    hasDefineOn = hasDefineOn .OR. INDEX(line, "defineOn: UNKNOWN") .GT. 0
  END DO readLoop
  CLOSE (unitNo)

  CALL OK(hasRank, "unknown rank is written")
  CALL OK(hasDefineOn, "unknown defineOn is written")
END BLOCK

END PROGRAM main
