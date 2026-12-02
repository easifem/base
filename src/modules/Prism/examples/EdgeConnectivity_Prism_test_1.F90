!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing EdgeConnectivity_Prism

PROGRAM main
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: EdgeConnectivity_Prism
USE ReferencePrism_Method, ONLY: GetEdgeConnectivity_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: nine edges, one edge per column
BLOCK
  INTEGER(I4B) :: ans(2, 9), expected(2, 9)
  expected = RESHAPE([1, 2, 1, 3, 1, 4, 2, 3, 2, 5, 3, 6, 4, 5, 4, 6, &
                      5, 6], [2, 9])
  ans = EdgeConnectivity_Prism(baseInterpol="LAGRANGE", &
                               baseContinuity="H1")
  CALL OK(ALL(ans .EQ. expected), "edge connectivity")
END BLOCK

! Test 2: same result as GetEdgeConnectivity_Prism
BLOCK
  INTEGER(I4B) :: ans(2, 9), con(2, 9)
  ans = EdgeConnectivity_Prism(baseInterpol="HIERARCHY", &
                               baseContinuity="H1")
  CALL GetEdgeConnectivity_Prism(con=con)
  CALL OK(ALL(ans .EQ. con), "matches GetEdgeConnectivity_Prism")
END BLOCK

END PROGRAM main
