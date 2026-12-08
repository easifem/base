!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing LagrangeInDOF_Prism for orders 1 to 4

PROGRAM main
USE PrismInterpolationUtility, ONLY: LagrangeInDOF_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: orders 1 and 2 have no interior dof
BLOCK
  CALL OK(LagrangeInDOF_Prism(order=1) .EQ. 0, "order 1 has 0 interior dof")
  CALL OK(LagrangeInDOF_Prism(order=2) .EQ. 0, "order 2 has 0 interior dof")
END BLOCK

! Test 2: interior of triangle times interior of line
BLOCK
  CALL OK(LagrangeInDOF_Prism(order=3) .EQ. 2, "order 3 has 2 interior dof")
  CALL OK(LagrangeInDOF_Prism(order=4) .EQ. 9, "order 4 has 9 interior dof")
END BLOCK

END PROGRAM main
