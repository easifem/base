!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Get of RealMatrix_ that returns a 2D array

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: Get
USE RealMatrix_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealMatrix_) :: obj
REAL(DFP) :: val(3, 3)
INTEGER(I4B) :: ii

! val(i, j) = i + 3 * (j - 1), so val = [1 4 7; 2 5 8; 3 6 9]
val = RESHAPE([(REAL(ii, DFP), ii=1, 9)], [3, 3])
CALL Initiate(obj, val)

! Test 1: Get with a real dataType returns all values
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = Get(obj, 1.0_DFP)
  CALL OK(ALL(ans .EQ. val), "Get1: all values")
END BLOCK

! Test 2: Get without dataType returns all values
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = Get(obj)
  CALL OK(ALL(ans .EQ. val), "Get1b: all values")
END BLOCK

! Test 3: Get with row and column indices
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = Get(obj, [1_I4B, 3_I4B], [2_I4B, 3_I4B], 1.0_DFP)
  CALL OK(ALL(ans .EQ. &
              RESHAPE([4.0_DFP, 6.0_DFP, 7.0_DFP, 9.0_DFP], [2, 2])), &
          "Get2: section by indices")
END BLOCK

! Test 4: Get with start, end and stride
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = Get(obj, 1_I4B, 3_I4B, 2_I4B, 1.0_DFP)
  CALL OK(ALL(ans .EQ. &
              RESHAPE([1.0_DFP, 3.0_DFP, 7.0_DFP, 9.0_DFP], [2, 2])), &
          "Get3: section by stride")
END BLOCK

! Test 5: Get of an empty matrix returns a 0 x 0 array
BLOCK
  TYPE(RealMatrix_) :: empty
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = Get(empty, 1.0_DFP)
  CALL OK(SIZE(ans) .EQ. 0, "Get1: empty matrix")
END BLOCK

END PROGRAM main
