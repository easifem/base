!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Copy a Stress into a Stress or a Rank2Tensor

PROGRAM main
USE BaseType, ONLY: Rank2Tensor_
USE BaseType, ONLY: Stress_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: StressMeasureCauchy
USE GlobalData, ONLY: StressMeasurePK2
USE Rank2Tensor_Method, ONLY: ASSIGNMENT(=)
USE Rank2Tensor_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: S0(3, 3) = RESHAPE([1.0_DFP, 4.0_DFP, 6.0_DFP, &
                                            4.0_DFP, 2.0_DFP, 5.0_DFP, &
                                            6.0_DFP, 5.0_DFP, 3.0_DFP], &
                                           [3, 3])

! Test 1: Stress into Stress keeps the stress measure
BLOCK
  TYPE(Stress_) :: sig1, sig2

  CALL Initiate(sig1, S0, StressMeasurePK2)
  CALL Initiate(sig2, sig1)
  CALL OK(MAXVAL(ABS(sig2%T - S0)) .LT. tol, "Stress copy: T")
  CALL OK(sig2%isSym, "Stress copy: isSym")
  CALL OK(sig2%stressType .EQ. StressMeasurePK2, &
          "Stress copy: stressType")
END BLOCK

! Test 2: assignment of a Stress to a Stress
BLOCK
  TYPE(Stress_) :: sig1, sig2

  CALL Initiate(sig1, S0, StressMeasurePK2)
  sig2 = sig1
  CALL OK(sig2%stressType .EQ. StressMeasurePK2, &
          "Stress = Stress: stressType")
END BLOCK

! Test 3: Rank2Tensor into Stress keeps the measure of the target
BLOCK
  TYPE(Rank2Tensor_) :: obj
  TYPE(Stress_) :: sig

  CALL Initiate(obj, S0, .TRUE.)
  CALL Initiate(sig, S0, StressMeasureCauchy)
  sig%T = 0.0_DFP
  CALL Initiate(sig, obj)
  CALL OK(MAXVAL(ABS(sig%T - S0)) .LT. tol, "Rank2Tensor to Stress: T")
  CALL OK(sig%stressType .EQ. StressMeasureCauchy, &
          "Rank2Tensor to Stress: stressType unchanged")
END BLOCK

! Test 4: Stress into Rank2Tensor copies T and isSym
BLOCK
  TYPE(Rank2Tensor_) :: obj
  TYPE(Stress_) :: sig

  CALL Initiate(sig, S0, StressMeasurePK2)
  obj = sig
  CALL OK(MAXVAL(ABS(obj%T - S0)) .LT. tol, "Stress to Rank2Tensor: T")
  CALL OK(obj%isSym, "Stress to Rank2Tensor: isSym")
END BLOCK

END PROGRAM main
