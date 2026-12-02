!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing GetColumn_ of RealMatrix_

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: GetColumn_
USE RealMatrix_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealMatrix_) :: obj
REAL(DFP) :: val(3, 2)

! val = [1 4; 2 5; 3 6]
val = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP], &
              [3, 2])
CALL Initiate(obj, val)

! Test 1: column 2 is [4, 5, 6]
BLOCK
  REAL(DFP) :: ans(5)
  INTEGER(I4B) :: tsize
  CALL GetColumn_(obj, 2_I4B, ans, tsize)
  CALL OK(tsize .EQ. 3, "GetColumn_: tsize is number of rows")
  CALL OK(ALL(ans(1:tsize) .EQ. [4.0_DFP, 5.0_DFP, 6.0_DFP]), &
          "GetColumn_: values of column 2")
END BLOCK

! Test 2: an empty matrix gives tsize = 0
BLOCK
  TYPE(RealMatrix_) :: empty
  REAL(DFP) :: ans(5)
  INTEGER(I4B) :: tsize
  CALL GetColumn_(empty, 1_I4B, ans, tsize)
  CALL OK(tsize .EQ. 0, "GetColumn_: empty matrix")
END BLOCK

END PROGRAM main
