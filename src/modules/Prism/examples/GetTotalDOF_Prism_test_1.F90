!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing GetTotalDOF_Prism for H1 Lagrange bases

PROGRAM main
USE PrismInterpolationUtility, ONLY: GetTotalDOF_Prism
USE PrismInterpolationUtility, ONLY: LagrangeDOF_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: total dof for orders 1 and 2
BLOCK
  CALL OK(GetTotalDOF_Prism(order=1, baseContinuity="H1", &
                            baseInterpolation="LAGRANGE") .EQ. 6, &
          "order 1 has 6 dof")
  CALL OK(GetTotalDOF_Prism(order=2, baseContinuity="H1", &
                            baseInterpolation="LAGRANGE") .EQ. 18, &
          "order 2 has 18 dof")
END BLOCK

! Test 2: same value as LagrangeDOF_Prism
BLOCK
  CALL OK(GetTotalDOF_Prism(order=3, baseContinuity="H1", &
                            baseInterpolation="LAGRANGE") &
          .EQ. LagrangeDOF_Prism(order=3), "matches LagrangeDOF_Prism")
END BLOCK

END PROGRAM main
