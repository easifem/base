!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Initiate from a points array and from sizes

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: Initiate
USE QuadraturePoint_Method, ONLY: QuadraturePointDisplay => Display
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(QuadraturePoint_) :: obj

! Test 1: Initiate from points, last row holds the weights
BLOCK
  REAL(DFP) :: points(3, 2)
  points(:, 1) = [0.1_DFP, 0.2_DFP, 0.5_DFP]
  points(:, 2) = [0.3_DFP, 0.4_DFP, 1.5_DFP]
  CALL Initiate(obj=obj, points=points)
  CALL QuadraturePointDisplay(obj, "obj: ")
END BLOCK

! Test 2: Initiate again with a smaller array, the shape changes
BLOCK
  REAL(DFP) :: points(2, 3)

  points(1, :) = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
  points(2, :) = [0.5_DFP, 1.0_DFP, 0.5_DFP]

  CALL Initiate(obj=obj, points=points)
  CALL QuadraturePointDisplay(obj, "obj: ")
END BLOCK

! Test 3: Initiate from sizes, points are zero
BLOCK
  CALL Initiate(obj=obj, tXi=3_I4B, tpoints=4_I4B)
  CALL QuadraturePointDisplay(obj, "obj: ")
END BLOCK

END PROGRAM main
