!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Get_ of RealMatrix_, which does not allocate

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

! Test 1: Get_ writes all values into a larger array
BLOCK
  REAL(DFP) :: ans(5, 5)
  INTEGER(I4B) :: nrow, ncol
  CALL Get_(obj, ans, nrow, ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 3, "Get_1: nrow and ncol")
  CALL OK(ALL(ans(1:nrow, 1:ncol) .EQ. val), "Get_1: values")
END BLOCK

! Test 2: Get_ with row and column indices
BLOCK
  REAL(DFP) :: ans(5, 5)
  INTEGER(I4B) :: nrow, ncol
  CALL Get_(obj, [1_I4B, 3_I4B], [2_I4B, 3_I4B], ans, nrow, ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "Get_2: nrow and ncol")
  CALL OK(ALL(ans(1:2, 1:2) .EQ. &
              RESHAPE([4.0_DFP, 6.0_DFP, 7.0_DFP, 9.0_DFP], [2, 2])), &
          "Get_2: values")
END BLOCK

! Test 3: Get_ of an empty matrix gives nrow = ncol = 0
BLOCK
  TYPE(RealMatrix_) :: empty
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol
  CALL Get_(empty, ans, nrow, ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "Get_1: empty matrix")
END BLOCK

END PROGRAM main
