!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing GetFaceConnectivity_Pyramid and FacetConnectivity_Pyramid

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle3
USE PyramidInterpolationUtility, ONLY: FacetConnectivity_Pyramid
USE ReferencePyramid_Method, ONLY: GetFaceConnectivity_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Face 1 is the quadrangle base, faces 2 to 5 are triangles.
! Unused entries of triangle faces are 0.
INTEGER(I4B), PARAMETER :: expected(4, 5) = RESHAPE([ &
                           1, 4, 3, 2, &
                           2, 3, 5, 0, &
                           3, 4, 5, 0, &
                           1, 5, 4, 0, &
                           1, 2, 5, 0], [4, 5])

! Test 1: face connectivity and its size
BLOCK
  INTEGER(I4B) :: con(4, 5), nrow, ncol
  con = -1
  CALL GetFaceConnectivity_Pyramid(con=con, nrow=nrow, ncol=ncol)
  CALL OK(nrow == 4 .AND. ncol == 5, &
          "GetFaceConnectivity_Pyramid: nrow and ncol")
  CALL OK(ALL(con == expected), &
          "GetFaceConnectivity_Pyramid: face nodes")
END BLOCK

! Test 2: FacetConnectivity_Pyramid stores size, type and nodes
BLOCK
  INTEGER(I4B) :: con(6, 5), iface
  LOGICAL :: isok
  con = FacetConnectivity_Pyramid(baseInterpol="LAGRANGE", &
                                  baseContinuity="H1")
  isok = con(1, 1) == 4 .AND. con(2, 1) == Quadrangle4
  DO iface = 2, 5
    isok = isok .AND. con(1, iface) == 3 .AND. con(2, iface) == Triangle3
  END DO
  CALL OK(isok, "FacetConnectivity_Pyramid: face size and type")
  CALL OK(ALL(con(3:6, :) == expected), &
          "FacetConnectivity_Pyramid: face nodes")
END BLOCK
END PROGRAM main
