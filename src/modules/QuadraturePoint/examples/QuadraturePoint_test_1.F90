!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing the QuadraturePoint and QuadraturePoint_Pointer functions

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: QuadraturePoint
USE QuadraturePoint_Method, ONLY: QuadraturePoint_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: points(3, 2)

points(:, 1) = [0.1_DFP, 0.2_DFP, 0.5_DFP]
points(:, 2) = [0.3_DFP, 0.4_DFP, 1.5_DFP]

! Test 1: QuadraturePoint returns a new object
BLOCK
  TYPE(QuadraturePoint_) :: obj

  obj = QuadraturePoint(points)

  CALL OK(obj%txi .EQ. 2_I4B, "QuadraturePoint: txi")
  CALL OK(ALL(ABS(obj%points - points) .LT. tol), &
          "QuadraturePoint: values")
END BLOCK

! Test 2: QuadraturePoint_Pointer returns a pointer to a new object
BLOCK
  TYPE(QuadraturePoint_), POINTER :: ptr

  ptr => QuadraturePoint_Pointer(points)

  CALL OK(ASSOCIATED(ptr), "QuadraturePoint_Pointer: associated")
  CALL OK(ptr%txi .EQ. 2_I4B, "QuadraturePoint_Pointer: txi")
  CALL OK(ALL(ABS(ptr%points - points) .LT. tol), &
          "QuadraturePoint_Pointer: values")

  DEALLOCATE (ptr)
END BLOCK

END PROGRAM main
