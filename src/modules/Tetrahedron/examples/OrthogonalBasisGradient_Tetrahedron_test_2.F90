!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing OrthogonalBasisGradient_Tetrahedron with exact values

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: OrthogonalBasis_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: &
  OrthogonalBasisGradient_Tetrahedron
IMPLICIT NONE

! Points: the four vertices, a point on the edge (3,4) and the centroid.
! Vertices 3 and 4 and the edge (3,4) are singular points of the collapsed
! coordinates. The basis functions are polynomials, so the gradient must be
! finite there.
INTEGER(I4B), PARAMETER :: np = 6
REAL(DFP) :: xu(3, np), xb(3, np)

xu(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
xu(:, 2) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
xu(:, 3) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
xu(:, 4) = [0.0_DFP, 0.0_DFP, 1.0_DFP]
xu(:, 5) = [0.0_DFP, 0.5_DFP, 0.5_DFP]
xu(:, 6) = [0.25_DFP, 0.25_DFP, 0.25_DFP]
xb = 2.0_DFP * xu - 1.0_DFP

! Test 1: order 1 on BIUNIT. The basis functions are
! 1, 1 + 2 z, 1 + 3 y / 2 + z / 2 and 1 + x + y / 2 + z / 2.
BLOCK
  REAL(DFP) :: g(np, 4, 3), exact(4, 3)
  CALL GetExact(exact)
  g = OrthogonalBasisGradient_Tetrahedron(order=1_I4B, xij=xb, &
                                          refTetrahedron="BIUNIT")
  CALL OK(IsSame(g, exact), "order 1: BIUNIT")
END BLOCK

! Test 2: order 1 on UNIT, the derivatives are twice as large
BLOCK
  REAL(DFP) :: g(np, 4, 3), exact(4, 3)
  CALL GetExact(exact)
  g = OrthogonalBasisGradient_Tetrahedron(order=1_I4B, xij=xu, &
                                          refTetrahedron="UNIT")
  CALL OK(IsSame(g, 2.0_DFP * exact), "order 1: UNIT")
END BLOCK

! Test 3: the gradient of the constant function is zero
BLOCK
  REAL(DFP) :: g(np, 1, 3)
  g = OrthogonalBasisGradient_Tetrahedron(order=0_I4B, xij=xu, &
                                          refTetrahedron="UNIT")
  CALL OK(ALL(ABS(g) .LT. 1.0E-12_DFP), "order 0: zero gradient")
END BLOCK

! Test 4: central differences of the basis at the centroid
BLOCK
  INTEGER(I4B) :: order
  DO order = 1, 5
    CALL OK(IsCentralDiff(order), &
            "order "//ToString(order)//": central differences")
  END DO
END BLOCK

CONTAINS

SUBROUTINE GetExact(ans)
  REAL(DFP), INTENT(OUT) :: ans(4, 3)
  ans(1, :) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
  ans(2, :) = [0.0_DFP, 0.0_DFP, 2.0_DFP]
  ans(3, :) = [0.0_DFP, 1.5_DFP, 0.5_DFP]
  ans(4, :) = [1.0_DFP, 0.5_DFP, 0.5_DFP]
END SUBROUTINE GetExact

FUNCTION IsSame(g, exact) RESULT(ans)
  REAL(DFP), INTENT(IN) :: g(:, :, :)
  REAL(DFP), INTENT(IN) :: exact(:, :)
  LOGICAL :: ans
  INTEGER(I4B) :: ii
  ans = .TRUE.
  DO ii = 1, SIZE(g, 1)
    ans = ans .AND. ALL(ABS(g(ii, :, :) - exact) .LT. 1.0E-10_DFP)
  END DO
END FUNCTION IsSame

FUNCTION IsCentralDiff(order) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: order
  LOGICAL :: ans
  REAL(DFP), PARAMETER :: h = 1.0E-5_DFP
  REAL(DFP), DIMENSION(1, (order + 1) * (order + 2) * (order + 3) / 6) :: &
    vp, vm
  REAL(DFP) :: g(1, (order + 1) * (order + 2) * (order + 3) / 6, 3)
  REAL(DFP) :: xp(3, 1), xm(3, 1)
  INTEGER(I4B) :: kk

  g = OrthogonalBasisGradient_Tetrahedron(order=order, xij=xu(:, 6:6), &
                                          refTetrahedron="UNIT")
  ans = .TRUE.
  DO kk = 1, 3
    xp = xu(:, 6:6)
    xm = xu(:, 6:6)
    xp(kk, 1) = xp(kk, 1) + h
    xm(kk, 1) = xm(kk, 1) - h
    vp = OrthogonalBasis_Tetrahedron(order=order, xij=xp, &
                                     refTetrahedron="UNIT")
    vm = OrthogonalBasis_Tetrahedron(order=order, xij=xm, &
                                     refTetrahedron="UNIT")
    ans = ans .AND. ALL(ABS(g(:, :, kk) - (vp - vm) / (2.0_DFP * h)) &
                        .LT. 1.0E-5_DFP)
  END DO
END FUNCTION IsCentralDiff

END PROGRAM main
