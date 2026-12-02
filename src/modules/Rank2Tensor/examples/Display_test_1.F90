!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Display a Rank2Tensor and a Stress

PROGRAM main
USE BaseType, ONLY: Rank2Tensor_
USE BaseType, ONLY: Stress_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: StressMeasurePK1
USE Rank2Tensor_Method, ONLY: ASSIGNMENT(=)
USE Rank2Tensor_Method, ONLY: Display
USE Rank2Tensor_Method, ONLY: Rank2Tensor
USE Rank2Tensor_Method, ONLY: Stress
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: S0(3, 3) = RESHAPE([1.0_DFP, 4.0_DFP, 6.0_DFP, &
                                            4.0_DFP, 2.0_DFP, 5.0_DFP, &
                                            6.0_DFP, 5.0_DFP, 3.0_DFP], &
                                           [3, 3])

! Test 1: display on stdout
BLOCK
  TYPE(Rank2Tensor_) :: obj
  TYPE(Stress_) :: sig

  obj = Rank2Tensor(S0, .TRUE.)
  CALL Display(obj, "obj: ")
  sig = Stress(S0, StressMeasurePK1)
  CALL Display(sig, "sig: ")
  CALL OK(.TRUE., "Display: runs")
END BLOCK

! Test 2: a Stress also writes its stress measure
BLOCK
  TYPE(Stress_) :: sig
  INTEGER(I4B) :: unitNo, ios
  CHARACTER(256) :: line, lastLine, errMsg

  sig = Stress(S0, StressMeasurePK1)
  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(sig, "sig: ", unitNo=unitNo)
  REWIND (unitNo)
  lastLine = ""
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=ios, IOMSG=errMsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (LEN_TRIM(line) .GT. 0) lastLine = line
  END DO readLoop
  CLOSE (unitNo)
  CALL OK(TRIM(lastLine) .EQ. "stress measure: first Piola-Kirchhoff", &
          "Display: stress measure line")
END BLOCK

END PROGRAM main
