!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Testing HeirarchicalBasisGradient_Tetrahedron with edge and
! facet orientation

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: HeirarchicalBasis_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: &
  HeirarchicalBasisGradient_Tetrahedron
IMPLICIT NONE

! The gradient must match the central difference of
! HeirarchicalBasis_Tetrahedron for every facet orientation. Three of
! the six edges are reversed.
! Order 5 everywhere gives 4 + 24 + 24 + 4 = 56 modes.
INTEGER(I4B), PARAMETER :: np = 3, p = 5, n = 56
REAL(DFP), PARAMETER :: tol = 1.0E-6_DFP
REAL(DFP) :: xu(3, np)
INTEGER(I4B) :: orient(2, 4), ir, is

xu(:, 1) = [0.1_DFP, 0.2_DFP, 0.3_DFP]
xu(:, 2) = [0.3_DFP, 0.15_DFP, 0.25_DFP]
xu(:, 3) = [0.05_DFP, 0.45_DFP, 0.2_DFP]

! Test 1 to 6: all six codes, each facet gets a different one
DO is = -1, 1, 2
  DO ir = 0, 2
    orient(1, :) = MODULO([ir, ir + 1, ir + 2, ir], 3)
    orient(2, :) = [is, -is, is, -is]
    CALL Check(orient, "rotation", ir, is)
  END DO
END DO

CONTAINS

SUBROUTINE Check(fo, label, r, s)
  INTEGER(I4B), INTENT(IN) :: fo(2, 4)
  !! orientation of the facets
  CHARACTER(*), INTENT(IN) :: label
  !! name of the check
  INTEGER(I4B), INTENT(IN) :: r, s
  !! code of facet 1

  REAL(DFP), PARAMETER :: h = 1.0E-5_DFP
  REAL(DFP) :: g(np, n, 3), gfd(np, n, 3), vp(np, n), vm(np, n)
  REAL(DFP) :: xp(3, np), xm(3, np)
  INTEGER(I4B) :: k
  CHARACTER(64) :: name
  INTEGER(I4B), PARAMETER :: eo(6) = [1, -1, -1, 1, -1, 1]

  g = HeirarchicalBasisGradient_Tetrahedron(order=p, pe1=p, pe2=p, &
        pe3=p, pe4=p, pe5=p, pe6=p, ps1=p, ps2=p, ps3=p, ps4=p, xij=xu, &
        refTetrahedron="UNIT", faceOrient=fo, edgeOrient=eo)

  DO k = 1, 3
    xp = xu
    xm = xu
    xp(k, :) = xp(k, :) + h
    xm(k, :) = xm(k, :) - h

    vp = HeirarchicalBasis_Tetrahedron(order=p, pe1=p, pe2=p, pe3=p, &
          pe4=p, pe5=p, pe6=p, ps1=p, ps2=p, ps3=p, ps4=p, xij=xp, &
          refTetrahedron="UNIT", faceOrient=fo, edgeOrient=eo)

    vm = HeirarchicalBasis_Tetrahedron(order=p, pe1=p, pe2=p, pe3=p, &
          pe4=p, pe5=p, pe6=p, ps1=p, ps2=p, ps3=p, ps4=p, xij=xm, &
          refTetrahedron="UNIT", faceOrient=fo, edgeOrient=eo)

    gfd(:, :, k) = (vp - vm) / (2.0_DFP * h)
  END DO

  WRITE (name, "(A, 1X, I0, A, I0)") label, r, ", reflection ", s
  CALL OK(MAXVAL(ABS(g - gfd)) .LT. tol, TRIM(name))
END SUBROUTINE Check

END PROGRAM main
