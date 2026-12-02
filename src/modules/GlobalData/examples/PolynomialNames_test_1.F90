!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Polynomial and quadrature names of GlobalData

PROGRAM main
USE GlobalData, ONLY: CenterQP
USE GlobalData, ONLY: ChebyshevPolynomial
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: EquidistanceLIP
USE GlobalData, ONLY: EquidistanceQP
USE GlobalData, ONLY: Gauss
USE GlobalData, ONLY: GaussChebyshev
USE GlobalData, ONLY: GaussChebyshevLobatto
USE GlobalData, ONLY: GaussJacobi
USE GlobalData, ONLY: GaussJacobiLobatto
USE GlobalData, ONLY: GaussLegendre
USE GlobalData, ONLY: GaussLegendreLIP
USE GlobalData, ONLY: GaussLegendreLobatto
USE GlobalData, ONLY: GaussLegendreQP
USE GlobalData, ONLY: GaussLobatto
USE GlobalData, ONLY: GaussLobattoLIP
USE GlobalData, ONLY: GaussQP
USE GlobalData, ONLY: GaussRadau
USE GlobalData, ONLY: GaussUltraspherical
USE GlobalData, ONLY: GaussUltrasphericalLobatto
USE GlobalData, ONLY: HeirarchicalPolynomial
USE GlobalData, ONLY: HierarchicalPolynomial
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: JacobiPolynomial
USE GlobalData, ONLY: LagrangePolynomial
USE GlobalData, ONLY: LegendrePolynomial
USE GlobalData, ONLY: LobattoPolynomial
USE GlobalData, ONLY: Monomial
USE GlobalData, ONLY: OrthogonalPolynomial
USE GlobalData, ONLY: SerendipityPolynomial
USE GlobalData, ONLY: UltrasphericalPolynomial
USE GlobalData, ONLY: UnscaledLobattoPolynomial
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: every polynomial name has its own number
BLOCK
  INTEGER(I4B) :: names(11)
  names = [Monomial, LagrangePolynomial, SerendipityPolynomial, &
           HierarchicalPolynomial, JacobiPolynomial, &
           UltrasphericalPolynomial, LegendrePolynomial, &
           ChebyshevPolynomial, LobattoPolynomial, OrthogonalPolynomial, &
           UnscaledLobattoPolynomial]
  CALL OK(AllDistinct(names), "polynomial names are distinct")
END BLOCK

! Test 2: the old spelling of hierarchical has the same number
BLOCK
  CALL OK(HeirarchicalPolynomial .EQ. HierarchicalPolynomial, &
          "both spellings agree")
END BLOCK

! Test 3: every quadrature family has its own number
BLOCK
  INTEGER(I4B) :: names(13)
  names = [CenterQP, Equidistance, Gauss, GaussRadau, GaussLobatto, &
           GaussLegendre, GaussLegendreLobatto, GaussChebyshev, &
           GaussChebyshevLobatto, GaussJacobi, GaussJacobiLobatto, &
           GaussUltraspherical, GaussUltrasphericalLobatto]
  CALL OK(AllDistinct(names), "quadrature names are distinct")
END BLOCK

! Test 4: the QP and LIP names are aliases of the quadrature names
BLOCK
  CALL OK(EquidistanceQP .EQ. Equidistance, "EquidistanceQP")
  CALL OK(GaussQP .EQ. Gauss, "GaussQP")
  CALL OK(GaussLegendreQP .EQ. GaussLegendre, "GaussLegendreQP")
  CALL OK(EquidistanceLIP .EQ. Equidistance, "EquidistanceLIP")
  CALL OK(GaussLobattoLIP .EQ. GaussLobatto, "GaussLobattoLIP")
  CALL OK(GaussLegendreLIP .EQ. GaussLegendre, "GaussLegendreLIP")
END BLOCK

CONTAINS

FUNCTION AllDistinct(x) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: x(:)
  LOGICAL :: ans
  INTEGER(I4B) :: ii

  ans = .TRUE.
  DO ii = 1, SIZE(x)
    IF (COUNT(x .EQ. x(ii)) .NE. 1) ans = .FALSE.
  END DO
END FUNCTION AllDistinct

END PROGRAM main
