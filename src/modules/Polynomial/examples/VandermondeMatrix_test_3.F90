!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: VandermondeMatrix gives a matrix without columns for a negative
! order

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: REAL32
USE InterpolationUtility, ONLY: VandermondeMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: order -1 gives SIZE(x) rows and no columns
BLOCK
  REAL(DFP) :: x(2)
  x = [1.0_DFP, 2.0_DFP]
  CALL OK(ALL(SHAPE(VandermondeMatrix(order=-1_I4B, x=x)) .EQ. [2, 0]), &
          "shape for order -1")
END BLOCK

! Test 2: order -3 also gives no columns
BLOCK
  REAL(DFP) :: x(3)
  x = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL OK(SIZE(VandermondeMatrix(order=-3_I4B, x=x), 2) .EQ. 0, &
          "no columns for order -3")
END BLOCK

! Test 3: the REAL32 version behaves the same
BLOCK
  REAL(REAL32) :: x(2)
  x = [1.0_REAL32, 2.0_REAL32]
  CALL OK(ALL(SHAPE(VandermondeMatrix(order=-1_I4B, x=x)) .EQ. [2, 0]), &
          "REAL32 shape for order -1")
END BLOCK

END PROGRAM main
