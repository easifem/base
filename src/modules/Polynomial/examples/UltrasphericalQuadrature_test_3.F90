!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: UltrasphericalQuadrature with onlyInside and without wt

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalQuadrature
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
INTEGER(I4B), PARAMETER :: n = 3

! Test 1: onlyInside returns the nodes when wt is absent
CALL CheckRule(qp%GaussRadauLeft, "GaussRadauLeft")
CALL CheckRule(qp%GaussRadauRight, "GaussRadauRight")
CALL CheckRule(qp%GaussLobatto, "GaussLobatto")

CONTAINS

SUBROUTINE CheckRule(quadType, msg)
  INTEGER(I4B), INTENT(IN) :: quadType
  CHARACTER(*), INTENT(IN) :: msg

  REAL(DFP) :: x(n), xw(n), w(n)

  ! The call without wt must give the same nodes as the call with wt
  CALL UltrasphericalQuadrature(n=n, lambda=lambda, pt=x, &
                                quadType=quadType, onlyInside=.TRUE.)
  CALL UltrasphericalQuadrature(n=n, lambda=lambda, pt=xw, wt=w, &
                                quadType=quadType, onlyInside=.TRUE.)
  CALL OK(MAXVAL(ABS(x - xw)) .LT. tol, msg//", onlyInside, no wt")
END SUBROUTINE CheckRule

END PROGRAM main
