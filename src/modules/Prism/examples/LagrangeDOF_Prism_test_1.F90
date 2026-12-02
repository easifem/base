!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing LagrangeDOF_Prism for orders 1 to 3

PROGRAM main
USE PrismInterpolationUtility, ONLY: LagrangeDOF_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: (order+1)**2 * (order+2) / 2 nodes
BLOCK
  CALL OK(LagrangeDOF_Prism(order=1) .EQ. 6, "order 1 has 6 dof")
  CALL OK(LagrangeDOF_Prism(order=2) .EQ. 18, "order 2 has 18 dof")
  CALL OK(LagrangeDOF_Prism(order=3) .EQ. 40, "order 3 has 40 dof")
END BLOCK

! Test 2: order 0 has a single dof
BLOCK
  CALL OK(LagrangeDOF_Prism(order=0) .EQ. 1, "order 0 has 1 dof")
END BLOCK

END PROGRAM main
