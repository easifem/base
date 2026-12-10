!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing HeirarchicalBasisGradient_Tetrahedron, mixed facet orders

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: HeirarchicalBasis_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: &
  HeirarchicalBasisGradient_Tetrahedron
IMPLICIT NONE

! The gradient must match the central difference of
! HeirarchicalBasis_Tetrahedron at every point.
! All edges have order 1 and the cell has order 1, so the modes are the 4
! vertex modes and the facet modes. A facet of order 3, 4 or 5 has 1, 3 or
! 6 modes.
INTEGER(I4B), PARAMETER :: np = 3
REAL(DFP), PARAMETER :: tol = 1.0E-6_DFP
REAL(DFP) :: xu(3, np), xb(3, np)

xu(:, 1) = [0.1_DFP, 0.2_DFP, 0.3_DFP]
xu(:, 2) = [0.3_DFP, 0.15_DFP, 0.25_DFP]
xu(:, 3) = [0.05_DFP, 0.45_DFP, 0.2_DFP]
xb = 2.0_DFP * xu - 1.0_DFP

! Test 1: the first facet has the lowest order
CALL Check(ps=[3_I4B, 4_I4B, 5_I4B, 3_I4B], n=15_I4B, x=xu, ref="UNIT", &
           label="facet orders 3, 4, 5, 3, UNIT")

! Test 2: the first facet has the highest order
CALL Check(ps=[5_I4B, 3_I4B, 2_I4B, 4_I4B], n=14_I4B, x=xu, ref="UNIT", &
           label="facet orders 5, 3, 2, 4, UNIT")

! Test 3: all facets have order 5
CALL Check(ps=[5_I4B, 5_I4B, 5_I4B, 5_I4B], n=28_I4B, x=xu, ref="UNIT", &
           label="facet orders 5, 5, 5, 5, UNIT")

! Test 4: mixed orders on BIUNIT
CALL Check(ps=[3_I4B, 4_I4B, 5_I4B, 3_I4B], n=15_I4B, x=xb, ref="BIUNIT", &
           label="facet orders 3, 4, 5, 3, BIUNIT")

CONTAINS

SUBROUTINE Check(ps, n, x, ref, label)
  INTEGER(I4B), INTENT(IN) :: ps(4)
  !! orders of the facets
  INTEGER(I4B), INTENT(IN) :: n
  !! number of modes
  REAL(DFP), INTENT(IN) :: x(:, :)
  !! points
  CHARACTER(*), INTENT(IN) :: ref
  !! reference tetrahedron
  CHARACTER(*), INTENT(IN) :: label
  !! name of the check

  REAL(DFP), PARAMETER :: h = 1.0E-5_DFP
  INTEGER(I4B), PARAMETER :: one = 1_I4B
  REAL(DFP) :: g(np, n, 3), gfd(np, n, 3), vp(np, n), vm(np, n)
  REAL(DFP) :: xp(3, np), xm(3, np)
  INTEGER(I4B) :: k

  g = HeirarchicalBasisGradient_Tetrahedron(order=one, pe1=one, pe2=one, &
        pe3=one, pe4=one, pe5=one, pe6=one, ps1=ps(1), ps2=ps(2), &
        ps3=ps(3), ps4=ps(4), xij=x, refTetrahedron=ref)

  DO k = 1, 3
    xp = x
    xm = x
    xp(k, :) = xp(k, :) + h
    xm(k, :) = xm(k, :) - h

    vp = HeirarchicalBasis_Tetrahedron(order=one, pe1=one, pe2=one, &
          pe3=one, pe4=one, pe5=one, pe6=one, ps1=ps(1), ps2=ps(2), &
          ps3=ps(3), ps4=ps(4), xij=xp, refTetrahedron=ref)

    vm = HeirarchicalBasis_Tetrahedron(order=one, pe1=one, pe2=one, &
          pe3=one, pe4=one, pe5=one, pe6=one, ps1=ps(1), ps2=ps(2), &
          ps3=ps(3), ps4=ps(4), xij=xm, refTetrahedron=ref)

    gfd(:, :, k) = (vp - vm) / (2.0_DFP * h)
  END DO

  CALL OK(MAXVAL(ABS(g - gfd)) .LT. tol, label)
END SUBROUTINE Check

END PROGRAM main
