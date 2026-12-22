!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing GetFaceConnectivity_Pyramid and FacetConnectivity_Pyramid

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle3
USE PyramidInterpolationUtility, ONLY: EquidistancePoint_Pyramid
USE PyramidInterpolationUtility, ONLY: FacetConnectivity_Pyramid
USE QuadrangleInterpolationUtility, ONLY: EquidistancePoint_Quadrangle
USE ReferencePyramid_Method, ONLY: GetFaceConnectivity_Pyramid
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: EquidistancePoint_Triangle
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

! Test 3: high orders, the nodes of a face are the points of the triangle or
! the quadrangle with the same vertices
BLOCK
  INTEGER(I4B) :: con(37, 5), nrow, ncol, order, iface, n
  REAL(DFP) :: vert(3, 5)
  REAL(DFP), ALLOCATABLE :: xij(:, :), want(:, :)
  LOGICAL :: isok

  vert = RefCoord_Pyramid("BIUNIT")
  DO order = 1, 5
    con = -1
    CALL GetFaceConnectivity_Pyramid(con=con, order=order, nrow=nrow, &
                                     ncol=ncol)
    n = (order + 1)**2
    isok = nrow == n .AND. ncol == 5 .AND. ALL(con(n + 1:, :) == -1)

    xij = EquidistancePoint_Pyramid(order=order, xij=vert)
    DO iface = 1, 5
      IF (iface == 1) THEN
        want = EquidistancePoint_Quadrangle(order=order, &
                                            xij=vert(:, expected(:, 1)))
      ELSE
        want = EquidistancePoint_Triangle(order=order, &
                                          xij=vert(:, expected(1:3, iface)))
      END IF
      n = SIZE(want, 2)
      isok = isok .AND. ALL(con(n + 1:nrow, iface) == 0)
      isok = isok .AND. MAXVAL(ABS(xij(:, con(1:n, iface)) - want)) &
             < 1.0E-12_DFP
    END DO
    CALL OK(isok, "GetFaceConnectivity_Pyramid: order "//ToString(order))
  END DO
END BLOCK

! Test 4: with 8 rows the order 2 result has no centre node, as in Pyramid13
BLOCK
  INTEGER(I4B) :: con(8, 5), nrow
  CALL GetFaceConnectivity_Pyramid(con=con, order=2_I4B, nrow=nrow)
  CALL OK(nrow == 8 .AND. ALL(con(:, 1) == [1, 4, 3, 2, 7, 11, 9, 6]) &
          .AND. ALL(con(:, 4) == [1, 5, 4, 8, 13, 7, 0, 0]), &
          "GetFaceConnectivity_Pyramid: order 2 with 8 rows")
END BLOCK
END PROGRAM main
