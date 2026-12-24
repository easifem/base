!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Initiate from a points array and from sizes

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: Initiate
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

  CALL OK(obj%txi .EQ. 2_I4B, "Initiate1: txi is SIZE(points, 1) - 1")
  CALL OK(ALL([obj%nrow, obj%ncol] .EQ. [3, 2]), "Initiate1: shape")
  CALL OK(ALL(ABS(obj%points(1:3, 1:2) - points) .LT. tol), &
          "Initiate1: values")
END BLOCK

! Test 2: Initiate again with a smaller array, the shape changes
BLOCK
  REAL(DFP) :: points(2, 3)

  points(1, :) = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
  points(2, :) = [0.5_DFP, 1.0_DFP, 0.5_DFP]

  CALL Initiate(obj=obj, points=points)

  CALL OK(obj%txi .EQ. 1_I4B, "Initiate1: txi after second call")
  CALL OK(ALL([obj%nrow, obj%ncol] .EQ. [2, 3]), &
          "Initiate1: shape after second call")
  CALL OK(ALL(ABS(obj%points(1:2, 1:3) - points) .LT. tol), &
          "Initiate1: values after second call")
END BLOCK

! Test 3: Initiate from sizes, points are zero
BLOCK
  CALL Initiate(obj=obj, tXi=3_I4B, tpoints=4_I4B)

  CALL OK(obj%txi .EQ. 3_I4B, "Initiate2: txi")
  CALL OK(ALL([obj%nrow, obj%ncol] .EQ. [4, 4]), &
          "Initiate2: shape is (txi + 1, tpoints)")
  CALL OK(ALL(obj%points(1:4, 1:4) .EQ. 0.0_DFP), &
          "Initiate2: points are zero")
END BLOCK

END PROGRAM main
