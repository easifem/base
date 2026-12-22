!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing GetEdgeConnectivity_Pyramid and EdgeConnectivity_Pyramid

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PyramidInterpolationUtility, ONLY: EdgeConnectivity_Pyramid
USE PyramidInterpolationUtility, ONLY: EquidistancePoint_Pyramid
USE ReferencePyramid_Method, ONLY: GetEdgeConnectivity_Pyramid
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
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

! Test 4: high orders, the nodes divide the edge into equal parts
BLOCK
  INTEGER(I4B) :: con(6, 8), nrow, ncol, order, ii, iedge
  REAL(DFP) :: vert(3, 5), want(3), r
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  LOGICAL :: isok

  vert = RefCoord_Pyramid("BIUNIT")
  DO order = 2, 5
    con = -1
    CALL GetEdgeConnectivity_Pyramid(con=con, order=order, nrow=nrow, &
                                     ncol=ncol)
    isok = nrow == order + 1 .AND. ncol == 8 .AND. &
           ALL(con(1:2, :) == expected) .AND. ALL(con(order + 2:, :) == -1)
    xij = EquidistancePoint_Pyramid(order=order, xij=vert)
    DO iedge = 1, 8
      DO ii = 1, order - 1
        r = REAL(ii, DFP) / REAL(order, DFP)
        want = (1.0_DFP - r) * vert(:, expected(1, iedge)) &
               + r * vert(:, expected(2, iedge))
        isok = isok .AND. ALL(ABS(xij(:, con(2 + ii, iedge)) - want) &
                              < 1.0E-12_DFP)
      END DO
    END DO
    CALL OK(isok, "GetEdgeConnectivity_Pyramid: order "//ToString(order))
  END DO

  ! a small array gets only the nodes that fit
  con = -1
  CALL GetEdgeConnectivity_Pyramid(con=con(1:2, :), order=3_I4B, nrow=nrow)
  CALL OK(nrow == 2 .AND. ALL(con(1:2, :) == expected), &
          "GetEdgeConnectivity_Pyramid: order 3 with 2 rows")
END BLOCK
END PROGRAM main
