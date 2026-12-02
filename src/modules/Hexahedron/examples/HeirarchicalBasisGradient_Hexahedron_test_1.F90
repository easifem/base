!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing HeirarchicalBasisGradient_Hexahedron and
! HeirarchicalBasisGradient_Hexahedron_, gradient of the hierarchical
! basis

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: HeirarchicalBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: &
  HeirarchicalBasisGradient_Hexahedron
USE HexahedronInterpolationUtility, ONLY: &
  HeirarchicalBasisGradient_Hexahedron_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: xij(3, 3)

xij(:, 1) = [0.2_DFP, -0.4_DFP, 0.6_DFP]
xij(:, 2) = [-0.3_DFP, 0.5_DFP, -0.7_DFP]
xij(:, 3) = [0.7_DFP, 0.9_DFP, 0.1_DFP]

! Test 1: order 1, vertex 1 is (1 - x) (1 - y) (1 - z) / 8
BLOCK
  REAL(DFP) :: g(3, 8, 3), x(3), y(3), z(3)

  x = xij(1, :)
  y = xij(2, :)
  z = xij(3, :)
  g = HeirarchicalBasisGradient_Hexahedron(p=1_I4B, q=1_I4B, r=1_I4B, &
                                           xij=xij)
  CALL OK(MAXVAL(ABS(g(:, 1, 1) + 0.125_DFP * (1.0_DFP - y) &
                     * (1.0_DFP - z))) .LT. tol, "vertex 1: d/dx")
  CALL OK(MAXVAL(ABS(g(:, 1, 2) + 0.125_DFP * (1.0_DFP - x) &
                     * (1.0_DFP - z))) .LT. tol, "vertex 1: d/dy")
  CALL OK(MAXVAL(ABS(g(:, 1, 3) + 0.125_DFP * (1.0_DFP - x) &
                     * (1.0_DFP - y))) .LT. tol, "vertex 1: d/dz")
END BLOCK

! Test 2: order 2, every gradient matches a central difference of
! HeirarchicalBasis_Hexahedron (the basis is quadratic per direction)
BLOCK
  REAL(DFP) :: g(3, 27, 3), bp(3, 27), bm(3, 27), xp(3, 3), xm(3, 3)
  REAL(DFP), PARAMETER :: h = 1.0E-3_DFP
  REAL(DFP) :: err
  INTEGER(I4B) :: idim

  g = HeirarchicalBasisGradient_Hexahedron(p=2_I4B, q=2_I4B, r=2_I4B, &
                                           xij=xij)
  err = 0.0_DFP
  DO idim = 1, 3
    xp = xij
    xm = xij
    xp(idim, :) = xp(idim, :) + h
    xm(idim, :) = xm(idim, :) - h
    bp = HeirarchicalBasis_Hexahedron(p=2_I4B, q=2_I4B, r=2_I4B, xij=xp)
    bm = HeirarchicalBasis_Hexahedron(p=2_I4B, q=2_I4B, r=2_I4B, xij=xm)
    err = MAX(err, MAXVAL(ABS(g(:, :, idim) - (bp - bm) / (2.0_DFP * h))))
  END DO
  CALL OK(err .LT. 1.0E-9_DFP, "order 2: gradient equals central difference")
END BLOCK

! Test 3: one order per edge, face and cell gives the same as p, q, r
BLOCK
  REAL(DFP) :: g(3, 27, 3), c(3, 27, 3)

  g = HeirarchicalBasisGradient_Hexahedron(p=2_I4B, q=2_I4B, r=2_I4B, &
                                           xij=xij)
  c = HeirarchicalBasisGradient_Hexahedron(pb1=2_I4B, pb2=2_I4B, &
                                pb3=2_I4B, pxy1=2_I4B, pxy2=2_I4B, &
                                pxz1=2_I4B, pxz2=2_I4B, pyz1=2_I4B, &
                                pyz2=2_I4B, px1=2_I4B, px2=2_I4B, &
                                px3=2_I4B, px4=2_I4B, py1=2_I4B, &
                                py2=2_I4B, py3=2_I4B, py4=2_I4B, &
                                pz1=2_I4B, pz2=2_I4B, pz3=2_I4B, &
                                pz4=2_I4B, xij=xij)
  CALL OK(MAXVAL(ABS(g - c)) .LT. tol, "all orders 2: same as p=q=r=2")
END BLOCK

! Test 4: the subroutine writes into a larger array
BLOCK
  REAL(DFP) :: g(3, 27, 3), ans(4, 30, 3)
  INTEGER(I4B) :: dim1, dim2, dim3

  g = HeirarchicalBasisGradient_Hexahedron(p=2_I4B, q=2_I4B, r=2_I4B, &
                                           xij=xij)
  CALL HeirarchicalBasisGradient_Hexahedron_(p=2_I4B, q=2_I4B, r=2_I4B, &
                                             xij=xij, ans=ans, dim1=dim1, &
                                             dim2=dim2, dim3=dim3)
  CALL OK(dim1 .EQ. 3 .AND. dim2 .EQ. 27 .AND. dim3 .EQ. 3, &
          "subroutine: dims are 3, 27, 3")
  CALL OK(MAXVAL(ABS(ans(1:3, 1:27, 1:3) - g)) .LT. tol, &
          "subroutine: same values as the function")
END BLOCK

END PROGRAM main
