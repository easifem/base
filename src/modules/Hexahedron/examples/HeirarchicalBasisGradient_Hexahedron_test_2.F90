!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Testing HeirarchicalBasisGradient_Hexahedron with edge and
! facet orientation

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE HexahedronInterpolationUtility, ONLY: HeirarchicalBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: &
  HeirarchicalBasisGradient_Hexahedron
IMPLICIT NONE

! The gradient must match the central difference of
! HeirarchicalBasis_Hexahedron. Each facet gets a different code, half
! the edges are reversed, and the orders differ per direction.
INTEGER(I4B), PARAMETER :: np = 3
REAL(DFP), PARAMETER :: tol = 1.0E-6_DFP, h = 1.0E-5_DFP
INTEGER(I4B), PARAMETER :: eo(12) = [1, -1, 1, -1, -1, 1, 1, -1, -1, 1, &
                                     -1, 1]
INTEGER(I4B), PARAMETER :: fo(3, 6) = RESHAPE([1, 1, 1, -1, 1, -1, &
                           1, -1, 1, -1, -1, -1, 1, -1, -1, -1, 1, 1], &
                                              [3, 6])
! fo2 has the two codes that fo leaves out, on every facet pair
INTEGER(I4B), PARAMETER :: fo2(3, 6) = RESHAPE([1, 1, -1, -1, -1, 1, &
                           1, 1, -1, -1, -1, 1, 1, 1, -1, -1, -1, 1], &
                                               [3, 6])
REAL(DFP) :: xij(3, np)

xij(:, 1) = [0.2_DFP, -0.4_DFP, 0.6_DFP]
xij(:, 2) = [-0.3_DFP, 0.5_DFP, -0.7_DFP]
xij(:, 3) = [0.7_DFP, 0.9_DFP, 0.1_DFP]

! Test 1: orders 4, 5, 3 in x, y, z
CALL Check(4_I4B, 5_I4B, 3_I4B, fo, "orders 4, 5, 3")

! Test 2: order 5 everywhere
CALL Check(5_I4B, 5_I4B, 5_I4B, fo, "order 5")

! Test 3: the two remaining facet codes, orders 4, 5, 3
CALL Check(4_I4B, 5_I4B, 3_I4B, fo2, "remaining facet codes")

CONTAINS

SUBROUTINE Check(p, q, r, faceOrient, label)
  INTEGER(I4B), INTENT(IN) :: p, q, r
  !! orders along x, y and z
  INTEGER(I4B), INTENT(IN) :: faceOrient(3, 6)
  !! facet codes
  CHARACTER(*), INTENT(IN) :: label
  !! name of the check

  REAL(DFP), ALLOCATABLE :: g(:, :, :), gfd(:, :, :), vp(:, :), vm(:, :)
  REAL(DFP) :: xp(3, np), xm(3, np)
  INTEGER(I4B) :: k

  g = HeirarchicalBasisGradient_Hexahedron(pb1=p, pb2=q, pb3=r, pxy1=p, &
        pxy2=q, pxz1=p, pxz2=r, pyz1=q, pyz2=r, px1=p, px2=p, px3=p, &
        px4=p, py1=q, py2=q, py3=q, py4=q, pz1=r, pz2=r, pz3=r, pz4=r, &
        xij=xij, edgeOrient=eo, faceOrient=faceOrient)

  ALLOCATE (gfd(SIZE(g, 1), SIZE(g, 2), 3))

  DO k = 1, 3
    xp = xij
    xm = xij
    xp(k, :) = xp(k, :) + h
    xm(k, :) = xm(k, :) - h

    vp = HeirarchicalBasis_Hexahedron(pb1=p, pb2=q, pb3=r, pxy1=p, &
          pxy2=q, pxz1=p, pxz2=r, pyz1=q, pyz2=r, px1=p, px2=p, px3=p, &
          px4=p, py1=q, py2=q, py3=q, py4=q, pz1=r, pz2=r, pz3=r, pz4=r, &
          xij=xp, edgeOrient=eo, faceOrient=faceOrient)
    vm = HeirarchicalBasis_Hexahedron(pb1=p, pb2=q, pb3=r, pxy1=p, &
          pxy2=q, pxz1=p, pxz2=r, pyz1=q, pyz2=r, px1=p, px2=p, px3=p, &
          px4=p, py1=q, py2=q, py3=q, py4=q, pz1=r, pz2=r, pz3=r, pz4=r, &
          xij=xm, edgeOrient=eo, faceOrient=faceOrient)

    gfd(:, :, k) = (vp - vm) / (2.0_DFP * h)
  END DO

  CALL OK(MAXVAL(ABS(g - gfd)) .LT. tol, label)
END SUBROUTINE Check

END PROGRAM main
