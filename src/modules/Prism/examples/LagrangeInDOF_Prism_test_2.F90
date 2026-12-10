!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing LagrangeInDOF_Prism for low orders

PROGRAM main
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: LagrangeInDOF_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: there are no DOF inside the prism for order 0, 1 and 2
CALL OK(LagrangeInDOF_Prism(order=0_I4B) .EQ. 0, "order 0 gives 0")
CALL OK(LagrangeInDOF_Prism(order=1_I4B) .EQ. 0, "order 1 gives 0")
CALL OK(LagrangeInDOF_Prism(order=2_I4B) .EQ. 0, "order 2 gives 0")

! Test 2: order 3 is the first order with DOF inside the prism
CALL OK(LagrangeInDOF_Prism(order=3_I4B) .EQ. 2, "order 3 gives 2")

END PROGRAM main
