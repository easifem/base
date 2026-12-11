!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: The stress derivatives take the symmetry flag from the stress

PROGRAM main
USE BaseType, ONLY: Rank2Tensor_
USE GlobalData, ONLY: DFP
USE Rank2Tensor_Method, ONLY: EquivalentStressDerivative
USE Rank2Tensor_Method, ONLY: J2Derivative
USE Rank2Tensor_Method, ONLY: J3Derivative
USE Rank2Tensor_Method, ONLY: Rank2Tensor
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: minSkew = 0.1_DFP
! Non-symmetric stress
REAL(DFP), PARAMETER :: a0(3, 3) = RESHAPE( &
                        [10.0_DFP, 2.0_DFP, 3.0_DFP, &
                         5.0_DFP, -20.0_DFP, 4.0_DFP, &
                         1.0_DFP, 7.0_DFP, 30.0_DFP], [3, 3])
! Symmetric stress
REAL(DFP), PARAMETER :: s0(3, 3) = 0.5_DFP * (a0 + TRANSPOSE(a0))

! Test 1: J2Derivative of a non-symmetric and of a symmetric stress
BLOCK
  TYPE(Rank2Tensor_) :: D

  D = J2Derivative(Rank2Tensor(a0, .FALSE.))
  CALL OK(MAXVAL(ABS(D%T - TRANSPOSE(D%T))) .GT. minSkew, &
          "J2: D is not symmetric")
  CALL OK(.NOT. D%isSym, "J2: isSym is false")

  D = J2Derivative(Rank2Tensor(s0, .TRUE.))
  CALL OK(D%isSym, "J2: isSym is true for a symmetric stress")
END BLOCK

! Test 2: J3Derivative of a non-symmetric and of a symmetric stress
BLOCK
  TYPE(Rank2Tensor_) :: D

  D = J3Derivative(Rank2Tensor(a0, .FALSE.))
  CALL OK(MAXVAL(ABS(D%T - TRANSPOSE(D%T))) .GT. minSkew, &
          "J3: D is not symmetric")
  CALL OK(.NOT. D%isSym, "J3: isSym is false")

  D = J3Derivative(Rank2Tensor(s0, .TRUE.))
  CALL OK(D%isSym, "J3: isSym is true for a symmetric stress")
END BLOCK

! Test 3: EquivalentStressDerivative of both stresses
BLOCK
  TYPE(Rank2Tensor_) :: D

  D = EquivalentStressDerivative(Rank2Tensor(a0, .FALSE.))
  CALL OK(MAXVAL(ABS(D%T - TRANSPOSE(D%T))) .GT. minSkew, &
          "equivalent: D is not symmetric")
  CALL OK(.NOT. D%isSym, "equivalent: isSym is false")

  D = EquivalentStressDerivative(Rank2Tensor(s0, .TRUE.))
  CALL OK(D%isSym, "equivalent: isSym is true for a symmetric stress")
END BLOCK

END PROGRAM main
