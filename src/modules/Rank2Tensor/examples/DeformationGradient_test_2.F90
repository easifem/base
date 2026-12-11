!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Without argument the deformation gradient is the identity

PROGRAM main
USE BaseType, ONLY: DeformationGradient_
USE BaseType, ONLY: LeftCauchyGreen_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Eye3
USE Rank2Tensor_Method, ONLY: DeformationGradient
USE Rank2Tensor_Method, ONLY: DeformationGradient_Pointer
USE Rank2Tensor_Method, ONLY: Jacobian
USE Rank2Tensor_Method, ONLY: LeftCauchyGreen
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: F is the undeformed state, J = 1
BLOCK
  TYPE(DeformationGradient_) :: F

  F = DeformationGradient()
  CALL OK(MAXVAL(ABS(F%T - Eye3)) .LT. tol, "F = I")
  CALL OK(F%isSym, "isSym is true")
  CALL OK(ABS(Jacobian(F) - 1.0_DFP) .LT. tol, "J = 1")
END BLOCK

! Test 2: same state as the left Cauchy-Green tensor without argument
BLOCK
  TYPE(DeformationGradient_) :: F
  TYPE(LeftCauchyGreen_) :: b

  F = DeformationGradient()
  b = LeftCauchyGreen()
  CALL OK(MAXVAL(ABS(b%T - MATMUL(F%T, TRANSPOSE(F%T)))) .LT. tol, &
          "b = F F^T")
END BLOCK

! Test 3: pointer to the undeformed state
BLOCK
  CLASS(DeformationGradient_), POINTER :: ptr

  ptr => DeformationGradient_Pointer()
  CALL OK(MAXVAL(ABS(ptr%T - Eye3)) .LT. tol, "pointer: F = I")
  CALL OK(ptr%isSym, "pointer: isSym is true")
  CALL OK(ABS(Jacobian(ptr) - 1.0_DFP) .LT. tol, "pointer: J = 1")
  DEALLOCATE (ptr)
END BLOCK

END PROGRAM main
