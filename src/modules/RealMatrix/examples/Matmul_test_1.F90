!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Matmul with RealMatrix_, arrays and RealVector_

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealMatrix_Method, ONLY: ASSIGNMENT(=)
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: Matmul
USE RealMatrix_Method, ONLY: TotalDimension
USE RealVector_Method, ONLY: RealVector
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealMatrix_) :: a
REAL(DFP) :: aval(2, 2)

! a = [1 2; 3 4]
aval = RESHAPE([1.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP], [2, 2])
CALL Initiate(a, aval)

! Test 1: product of two RealMatrix_, a * a = [7 10; 15 22]
BLOCK
  TYPE(RealMatrix_) :: ans
  ans = Matmul(a, a)
  CALL OK(ALL(ans%val .EQ. &
              RESHAPE([7.0_DFP, 15.0_DFP, 10.0_DFP, 22.0_DFP], [2, 2])), &
          "MatMul1: matrix times matrix")
  CALL OK(TotalDimension(ans) .EQ. 2, "MatMul1: total dimension")
END BLOCK

! Test 2: RealMatrix_ times a 1D array, a * [1, 1] = [3, 7]
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)
  ans = Matmul(a, [1.0_DFP, 1.0_DFP])
  CALL OK(ALL(ans .EQ. [3.0_DFP, 7.0_DFP]), "MatMul2: matrix times array")
END BLOCK

! Test 3: RealMatrix_ times a RealVector_, a * [1, -1] = [-1, -1]
BLOCK
  TYPE(RealVector_) :: vec, ans
  vec = RealVector([1.0_DFP, -1.0_DFP])
  ans = Matmul(a, vec)
  CALL OK(ALL(ans%val .EQ. [-1.0_DFP, -1.0_DFP]), &
          "MatMul3: matrix times RealVector_")
END BLOCK

END PROGRAM main
