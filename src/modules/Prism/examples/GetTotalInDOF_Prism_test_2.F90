!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing GetTotalInDOF_Prism for low orders

PROGRAM main
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: GetTotalInDOF_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ii, ans(4)

DO ii = 1, 4
  ans(ii) = GetTotalInDOF_Prism(order=ii - 1_I4B, baseContinuity="H1", &
                                baseInterpolation="Lagrange")
END DO

! Test 1: there are no DOF inside the prism for order 0, 1 and 2
CALL OK(ALL(ans(1:3) .EQ. 0), "orders 0, 1 and 2 give 0")

! Test 2: order 3 is the first order with DOF inside the prism
CALL OK(ans(4) .EQ. 2, "order 3 gives 2")

END PROGRAM main
