!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: The number of interior DOF of a pyramid is never negative

PROGRAM main
USE GlobalData, ONLY: I4B
USE PyramidInterpolationUtility, ONLY: GetTotalInDOF_Pyramid
USE PyramidInterpolationUtility, ONLY: LagrangeInDOF_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

! number of interior DOF for orders 0 to 4
INTEGER(I4B), PARAMETER :: want(0:4) = [0, 0, 0, 1, 5]
INTEGER(I4B) :: p, lagrange(0:4), total(0:4)

DO p = 0, 4
  lagrange(p) = LagrangeInDOF_Pyramid(order=p)
  total(p) = GetTotalInDOF_Pyramid(order=p, baseContinuity="H1", &
                                   baseInterpolation="LAGRANGE")
END DO

! Test 1: order 0 has no interior DOF
CALL OK(lagrange(0) .EQ. 0, "LagrangeInDOF_Pyramid: order 0")
CALL OK(total(0) .EQ. 0, "GetTotalInDOF_Pyramid: order 0")

! Test 2: the other orders
CALL OK(ALL(lagrange .EQ. want), "LagrangeInDOF_Pyramid: orders 0 to 4")
CALL OK(ALL(total .EQ. want), "GetTotalInDOF_Pyramid: orders 0 to 4")

END PROGRAM main
