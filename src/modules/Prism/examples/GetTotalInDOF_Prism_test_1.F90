!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing GetTotalInDOF_Prism for H1 Lagrange bases

PROGRAM main
USE PrismInterpolationUtility, ONLY: GetTotalInDOF_Prism
USE PrismInterpolationUtility, ONLY: LagrangeInDOF_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a linear prism has no interior dof
BLOCK
  CALL OK(GetTotalInDOF_Prism(order=1, baseContinuity="H1", &
                              baseInterpolation="LAGRANGE") .EQ. 0, &
          "order 1 has 0 interior dof")
END BLOCK

! Test 2: same value as LagrangeInDOF_Prism
BLOCK
  CALL OK(GetTotalInDOF_Prism(order=3, baseContinuity="H1", &
                              baseInterpolation="LAGRANGE") .EQ. 2, &
          "order 3 has 2 interior dof")
  CALL OK(GetTotalInDOF_Prism(order=4, baseContinuity="H1", &
                              baseInterpolation="LAGRANGE") &
          .EQ. LagrangeInDOF_Prism(order=4), "matches LagrangeInDOF_Prism")
END BLOCK

END PROGRAM main
