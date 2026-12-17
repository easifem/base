!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing HeirarchicalBasis_Hexahedron and
! HeirarchicalBasis_Hexahedron_, hierarchical (Lobatto) basis

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: CellBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: HeirarchicalBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: HeirarchicalBasis_Hexahedron_
USE HexahedronInterpolationUtility, ONLY: VertexBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: xEdgeBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: xyFacetBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: yzFacetBasis_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: xij(3, 3)

xij(:, 1) = [0.2_DFP, -0.4_DFP, 0.6_DFP]
xij(:, 2) = [-0.3_DFP, 0.5_DFP, -0.7_DFP]
xij(:, 3) = [0.7_DFP, 0.9_DFP, 0.1_DFP]

! Test 1: order 1 is the vertex basis
BLOCK
  REAL(DFP) :: b(3, 8), v(3, 8)

  b = HeirarchicalBasis_Hexahedron(p=1_I4B, q=1_I4B, r=1_I4B, xij=xij)
  v = VertexBasis_Hexahedron(xij=xij)
  CALL OK(MAXVAL(ABS(b - v)) .LT. tol, "order 1: vertex basis")
END BLOCK

! Test 2: order 2 has 27 functions in the order
! vertex (1-8), edges 1 to 12 of EdgeConnectivity_Hexahedron (9-20),
! facets 1 to 6 of FacetConnectivity_Hexahedron (21-26), cell (27).
! Edge 1 is (1,2) and edge 6 is (3,4), both along x. Facets 1 and 2 are
! z = -1 and z = 1, facets 3 and 4 are x = -1 and x = 1.
! At order 2 every mode has even degree, so the direction does not
! matter.
BLOCK
  REAL(DFP) :: b(3, 27), c(3, 4), f(3, 2), g(3, 1)
  REAL(DFP) :: x(3), y(3), z(3)

  x = xij(1, :)
  y = xij(2, :)
  z = xij(3, :)

  b = HeirarchicalBasis_Hexahedron(p=2_I4B, q=2_I4B, r=2_I4B, xij=xij)

  c = xEdgeBasis_Hexahedron(pe1=2_I4B, pe2=2_I4B, pe3=2_I4B, pe4=2_I4B, &
                            x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b(:, 9) - c(:, 1))) .LT. tol, "column 9: edge (1,2)")
  CALL OK(MAXVAL(ABS(b(:, 14) - c(:, 2))) .LT. tol, "column 14: edge (3,4)")

  f = xyFacetBasis_Hexahedron(n1=2_I4B, n2=2_I4B, x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b(:, 21:22) - f)) .LT. tol, "columns 21-22: z facets")

  f = yzFacetBasis_Hexahedron(n1=2_I4B, n2=2_I4B, x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b(:, 23:24) - f)) .LT. tol, "columns 23-24: x facets")

  g = CellBasis_Hexahedron(n1=2_I4B, n2=2_I4B, n3=2_I4B, x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b(:, 27) - g(:, 1))) .LT. tol, "column 27: cell")
END BLOCK

! Test 3: one order per edge, face and cell gives the same as p, q, r
BLOCK
  REAL(DFP) :: b(3, 27), c(3, 27)

  b = HeirarchicalBasis_Hexahedron(p=2_I4B, q=2_I4B, r=2_I4B, xij=xij)
  c = HeirarchicalBasis_Hexahedron(pb1=2_I4B, pb2=2_I4B, pb3=2_I4B, &
                                   pxy1=2_I4B, pxy2=2_I4B, pxz1=2_I4B, &
                                   pxz2=2_I4B, pyz1=2_I4B, pyz2=2_I4B, &
                                   px1=2_I4B, px2=2_I4B, px3=2_I4B, &
                                   px4=2_I4B, py1=2_I4B, py2=2_I4B, &
                                   py3=2_I4B, py4=2_I4B, pz1=2_I4B, &
                                   pz2=2_I4B, pz3=2_I4B, pz4=2_I4B, xij=xij)
  CALL OK(MAXVAL(ABS(b - c)) .LT. tol, "all orders 2: same as p=q=r=2")
END BLOCK

! Test 4: order 2 only on x edge 1, all else order 1: 9 functions
BLOCK
  REAL(DFP) :: c(3, 9), e(3, 1)

  c = HeirarchicalBasis_Hexahedron(pb1=1_I4B, pb2=1_I4B, pb3=1_I4B, &
                                   pxy1=1_I4B, pxy2=1_I4B, pxz1=1_I4B, &
                                   pxz2=1_I4B, pyz1=1_I4B, pyz2=1_I4B, &
                                   px1=2_I4B, px2=1_I4B, px3=1_I4B, &
                                   px4=1_I4B, py1=1_I4B, py2=1_I4B, &
                                   py3=1_I4B, py4=1_I4B, pz1=1_I4B, &
                                   pz2=1_I4B, pz3=1_I4B, pz4=1_I4B, xij=xij)
  e = xEdgeBasis_Hexahedron(pe1=2_I4B, pe2=1_I4B, pe3=1_I4B, pe4=1_I4B, &
                            x=xij(1, :), y=xij(2, :), z=xij(3, :))
  CALL OK(MAXVAL(ABS(c(:, 9) - e(:, 1))) .LT. tol, &
          "one edge of order 2: column 9 is its edge function")
END BLOCK

! Test 5: the subroutines write into larger arrays
BLOCK
  REAL(DFP) :: b(3, 27), ans(5, 30)
  INTEGER(I4B) :: nrow, ncol

  b = HeirarchicalBasis_Hexahedron(p=2_I4B, q=2_I4B, r=2_I4B, xij=xij)
  CALL HeirarchicalBasis_Hexahedron_(p=2_I4B, q=2_I4B, r=2_I4B, xij=xij, &
                                     ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 27, "subroutine: nrow=3, ncol=27")
  CALL OK(MAXVAL(ABS(ans(1:3, 1:27) - b)) .LT. tol, &
          "subroutine: same values as the function")

  CALL HeirarchicalBasis_Hexahedron_(pb1=2_I4B, pb2=2_I4B, pb3=2_I4B, &
                                     pxy1=2_I4B, pxy2=2_I4B, pxz1=2_I4B, &
                                     pxz2=2_I4B, pyz1=2_I4B, pyz2=2_I4B, &
                                     px1=2_I4B, px2=2_I4B, px3=2_I4B, &
                                     px4=2_I4B, py1=2_I4B, py2=2_I4B, &
                                     py3=2_I4B, py4=2_I4B, pz1=2_I4B, &
                                     pz2=2_I4B, pz3=2_I4B, pz4=2_I4B, &
                                     xij=xij, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 27, &
          "subroutine, all orders: nrow=3, ncol=27")
  CALL OK(MAXVAL(ABS(ans(1:3, 1:27) - b)) .LT. tol, &
          "subroutine, all orders: same values")
END BLOCK

END PROGRAM main
