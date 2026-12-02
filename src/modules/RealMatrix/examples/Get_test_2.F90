!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Get of RealMatrix_ that returns a RealMatrix_

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE BaseType, ONLY: TypeRealMatrix
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: ASSIGNMENT(=)
USE RealMatrix_Method, ONLY: Get
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: TotalDimension
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealMatrix_) :: obj
REAL(DFP) :: val(3, 3)
INTEGER(I4B) :: ii

! val = [1 4 7; 2 5 8; 3 6 9]
val = RESHAPE([(REAL(ii, DFP), ii=1, 9)], [3, 3])
CALL Initiate(obj, val)

! Test 1: Get with a RealMatrix_ dataType returns a copy
BLOCK
  TYPE(RealMatrix_) :: ans
  ans = Get(obj, TypeRealMatrix)
  CALL OK(ALL(ans%val .EQ. val), "Get4: copy")
  CALL OK(TotalDimension(ans) .EQ. 2, "Get4: total dimension")
END BLOCK

! Test 2: Get with row and column indices
BLOCK
  TYPE(RealMatrix_) :: ans
  ans = Get(obj, [2_I4B], [1_I4B, 3_I4B], TypeRealMatrix)
  CALL OK(ALL(SHAPE(ans%val) .EQ. [1, 2]), "Get5: shape")
  CALL OK(ALL(ans%val(1, :) .EQ. [2.0_DFP, 8.0_DFP]), "Get5: values")
END BLOCK

! Test 3: Get with start, end and stride
BLOCK
  TYPE(RealMatrix_) :: ans
  ans = Get(obj, 2_I4B, 3_I4B, 1_I4B, TypeRealMatrix)
  CALL OK(ALL(ans%val .EQ. &
              RESHAPE([5.0_DFP, 6.0_DFP, 8.0_DFP, 9.0_DFP], [2, 2])), &
          "Get6: section by stride")
END BLOCK

END PROGRAM main
