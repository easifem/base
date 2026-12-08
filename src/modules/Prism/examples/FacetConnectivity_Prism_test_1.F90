!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing FacetConnectivity_Prism

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle3
USE PrismInterpolationUtility, ONLY: FacetConnectivity_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: row 1 holds the node count, row 2 the face element type
BLOCK
  INTEGER(I4B) :: ans(6, 5)
  ans = FacetConnectivity_Prism(baseInterpol="LAGRANGE", &
                                baseContinuity="H1")
  CALL OK(ALL(ans(1, :) .EQ. [3, 4, 4, 4, 3]), "nodes per face")
  CALL OK(ALL(ans(2, :) .EQ. [Triangle3, Quadrangle4, Quadrangle4, &
                              Quadrangle4, Triangle3]), "face types")
END BLOCK

! Test 2: rows 3 to 2+ans(1,iface) hold the face nodes
BLOCK
  INTEGER(I4B) :: ans(6, 5)
  ans = FacetConnectivity_Prism(baseInterpol="LAGRANGE", &
                                baseContinuity="H1")
  CALL OK(ALL(ans(3:5, 1) .EQ. [1, 3, 2]), "bottom face nodes")
  CALL OK(ALL(ans(3:6, 2) .EQ. [2, 3, 6, 5]), "face 2 nodes")
  CALL OK(ALL(ans(3:6, 3) .EQ. [1, 2, 5, 4]), "face 3 nodes")
  CALL OK(ALL(ans(3:6, 4) .EQ. [1, 4, 6, 3]), "face 4 nodes")
  CALL OK(ALL(ans(3:5, 5) .EQ. [4, 5, 6]), "top face nodes")
END BLOCK

END PROGRAM main
