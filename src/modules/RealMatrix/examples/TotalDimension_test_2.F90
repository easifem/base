!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Routines that fill a RealMatrix_ set total dimension to 2

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: NodesToDOF
USE RealMatrix_Method, ONLY: Convert
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: RANDOM_NUMBER
USE RealMatrix_Method, ONLY: Set
USE RealMatrix_Method, ONLY: TotalDimension
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Set with a 2D array sets total dimension to 2
BLOCK
  TYPE(RealMatrix_) :: obj
  REAL(DFP) :: val(2, 2)
  val = 1.0_DFP
  CALL Set(obj, val)
  CALL OK(TotalDimension(obj) .EQ. 2, "Set: total dimension is 2")
END BLOCK

! Test 2: RANDOM_NUMBER with m and n sets total dimension to 2
BLOCK
  TYPE(RealMatrix_) :: obj
  CALL RANDOM_NUMBER(obj, 2_I4B, 3_I4B)
  CALL OK(TotalDimension(obj) .EQ. 2, &
          "RANDOM_NUMBER: total dimension is 2")
END BLOCK

! Test 3: Convert sets total dimension of the output to 2
BLOCK
  TYPE(RealMatrix_) :: from, to
  REAL(DFP) :: val(4, 4)
  val = 1.0_DFP
  CALL Initiate(from, val)
  CALL Convert(from, to, NodesToDOF, 2_I4B, 2_I4B)
  CALL OK(TotalDimension(to) .EQ. 2, "Convert: total dimension is 2")
END BLOCK

END PROGRAM main
