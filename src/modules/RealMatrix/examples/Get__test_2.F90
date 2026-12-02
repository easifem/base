!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Get_ of RealMatrix_ with start, end and stride

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: Get_
USE RealMatrix_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealMatrix_) :: obj
REAL(DFP) :: val(3, 3)
INTEGER(I4B) :: ii

! val = [1 4 7; 2 5 8; 3 6 9]
val = RESHAPE([(REAL(ii, DFP), ii=1, 9)], [3, 3])
CALL Initiate(obj, val)

! Test 1: rows and columns 1 and 3 (start 1, end 3, stride 2)
BLOCK
  REAL(DFP) :: ans(5, 5)
  INTEGER(I4B) :: nrow, ncol
  ans = 0.0_DFP
  CALL Get_(obj, 1_I4B, 3_I4B, 2_I4B, ans, nrow, ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "Get_3: nrow and ncol")
  CALL OK(ALL(ans(1:2, 1:2) .EQ. &
              RESHAPE([1.0_DFP, 3.0_DFP, 7.0_DFP, 9.0_DFP], [2, 2])), &
          "Get_3: values")
END BLOCK

! Test 2: the whole matrix (start 1, end 3, stride 1)
BLOCK
  REAL(DFP) :: ans(5, 5)
  INTEGER(I4B) :: nrow, ncol
  ans = 0.0_DFP
  CALL Get_(obj, 1_I4B, 3_I4B, 1_I4B, ans, nrow, ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 3, "Get_3: whole matrix size")
  CALL OK(ALL(ans(1:3, 1:3) .EQ. val), "Get_3: whole matrix values")
END BLOCK

END PROGRAM main
