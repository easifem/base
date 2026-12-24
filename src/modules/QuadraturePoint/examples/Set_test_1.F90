!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Set of quadrature points and weights

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: Initiate
USE QuadraturePoint_Method, ONLY: Set
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(QuadraturePoint_) :: obj

! Test 1: Set on an object of the same shape
BLOCK
  REAL(DFP) :: points(2, 3)

  CALL Initiate(obj=obj, tXi=1_I4B, tpoints=3_I4B)

  points(1, :) = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
  points(2, :) = [0.5_DFP, 1.0_DFP, 0.5_DFP]
  CALL Set(obj=obj, points=points)

  CALL OK(obj%txi .EQ. 1_I4B, "Set: txi")
  CALL OK(ALL(ABS(obj%points(1:2, 1:3) - points) .LT. tol), "Set: values")
END BLOCK

! Test 2: Set on an object of another shape
BLOCK
  REAL(DFP) :: points(4, 1)

  points(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP, 8.0_DFP]
  CALL Set(obj=obj, points=points)

  CALL OK(obj%txi .EQ. 3_I4B, "Set: txi after shape change")
  CALL OK(ALL([obj%nrow, obj%ncol] .EQ. [4, 1]), &
          "Set: shape after shape change")
  CALL OK(ABS(obj%points(4, 1) - 8.0_DFP) .LT. tol, &
          "Set: weight after shape change")
END BLOCK

END PROGRAM main
