!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing GetEdgeConnectivity_Pyramid and EdgeConnectivity_Pyramid

PROGRAM main
USE GlobalData, ONLY: I4B
USE PyramidInterpolationUtility, ONLY: EdgeConnectivity_Pyramid
USE ReferencePyramid_Method, ONLY: GetEdgeConnectivity_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: expected(2, 8) = RESHAPE([ &
                           1, 2, 1, 4, 1, 5, 2, 3, &
                           2, 5, 3, 4, 3, 5, 4, 5], [2, 8])

! Test 1: edge connectivity and its size
BLOCK
  INTEGER(I4B) :: con(2, 8), nrow, ncol
  con = 0
  CALL GetEdgeConnectivity_Pyramid(con=con, nrow=nrow, ncol=ncol)
  CALL OK(nrow == 2 .AND. ncol == 8, &
          "GetEdgeConnectivity_Pyramid: nrow and ncol")
  CALL OK(ALL(con == expected), &
          "GetEdgeConnectivity_Pyramid: edge nodes")
END BLOCK

! Test 2: each edge has two different vertices in 1..5
BLOCK
  INTEGER(I4B) :: con(2, 8)
  CALL GetEdgeConnectivity_Pyramid(con=con)
  CALL OK(ALL(con(1, :) /= con(2, :)) .AND. ALL(con >= 1) &
          .AND. ALL(con <= 5), "GetEdgeConnectivity_Pyramid: valid edges")
END BLOCK

! Test 3: EdgeConnectivity_Pyramid gives the same edges
BLOCK
  INTEGER(I4B) :: con(2, 8)
  con = EdgeConnectivity_Pyramid(baseInterpol="LAGRANGE", &
                                 baseContinuity="H1")
  CALL OK(ALL(con == expected), "EdgeConnectivity_Pyramid: edge nodes")
END BLOCK
END PROGRAM main
