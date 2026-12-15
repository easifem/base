!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalQuadrature for all rules and onlyInside

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalQuadrature
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
REAL(DFP), PARAMETER :: mypi = 3.14159265358979324_DFP

! Test 1: the weights integrate 1 and x**2 with the weight SQRT(1-x**2)
CALL CheckRule(qp%Gauss, "Gauss")
CALL CheckRule(qp%GaussRadau, "GaussRadau")
CALL CheckRule(qp%GaussRadauLeft, "GaussRadauLeft")
CALL CheckRule(qp%GaussRadauRight, "GaussRadauRight")
CALL CheckRule(qp%GaussLobatto, "GaussLobatto")

! Test 2: end points
BLOCK
  REAL(DFP) :: x(4)
  CALL UltrasphericalQuadrature(n=4_I4B, lambda=lambda, pt=x, &
                                quadType=qp%GaussRadauLeft)
  CALL OK(ABS(x(1) + 1.0_DFP) .LT. tol, "GaussRadauLeft has -1")
  CALL UltrasphericalQuadrature(n=4_I4B, lambda=lambda, pt=x, &
                                quadType=qp%GaussRadauRight)
  CALL OK(ABS(x(4) - 1.0_DFP) .LT. tol, "GaussRadauRight has 1")
  CALL UltrasphericalQuadrature(n=4_I4B, lambda=lambda, pt=x, &
                                quadType=qp%GaussLobatto)
  CALL OK(ABS(x(1) + 1.0_DFP) .LT. tol .AND. &
          ABS(x(4) - 1.0_DFP) .LT. tol, "GaussLobatto has -1 and 1")
END BLOCK

! Test 3: onlyInside gives the interior points of the larger rule
BLOCK
  REAL(DFP) :: x(3), w(3), xr(4), wr(4), xl(5), wl(5)

  CALL UltrasphericalQuadrature(n=3_I4B, lambda=lambda, pt=x, wt=w, &
                                quadType=qp%GaussRadauLeft, &
                                onlyInside=math%yes)
  CALL UltrasphericalQuadrature(n=4_I4B, lambda=lambda, pt=xr, wt=wr, &
                                quadType=qp%GaussRadauLeft)
  CALL OK(MAXVAL(ABS(x - xr(2:4))) .LT. tol .AND. &
          MAXVAL(ABS(w - wr(2:4))) .LT. tol, &
          "GaussRadauLeft, onlyInside")

  CALL UltrasphericalQuadrature(n=3_I4B, lambda=lambda, pt=x, wt=w, &
                                quadType=qp%GaussRadauRight, &
                                onlyInside=math%yes)
  CALL UltrasphericalQuadrature(n=4_I4B, lambda=lambda, pt=xr, wt=wr, &
                                quadType=qp%GaussRadauRight)
  CALL OK(MAXVAL(ABS(x - xr(1:3))) .LT. tol .AND. &
          MAXVAL(ABS(w - wr(1:3))) .LT. tol, &
          "GaussRadauRight, onlyInside")

  CALL UltrasphericalQuadrature(n=3_I4B, lambda=lambda, pt=x, wt=w, &
                                quadType=qp%GaussLobatto, &
                                onlyInside=math%yes)
  CALL UltrasphericalQuadrature(n=5_I4B, lambda=lambda, pt=xl, wt=wl, &
                                quadType=qp%GaussLobatto)
  CALL OK(MAXVAL(ABS(x - xl(2:4))) .LT. tol .AND. &
          MAXVAL(ABS(w - wl(2:4))) .LT. tol, &
          "GaussLobatto, onlyInside")
END BLOCK

CONTAINS

SUBROUTINE CheckRule(quadType, msg)
  INTEGER(I4B), INTENT(IN) :: quadType
  CHARACTER(*), INTENT(IN) :: msg

  REAL(DFP) :: x(4), w(4)

  CALL UltrasphericalQuadrature(n=4_I4B, lambda=lambda, pt=x, wt=w, &
                                quadType=quadType)
  CALL OK(ABS(SUM(w) - 0.5_DFP * mypi) .LT. tol, &
          msg//" integrates one")
  CALL OK(ABS(SUM(w * x**2) - 0.125_DFP * mypi) .LT. tol, &
          msg//" integrates x**2")
END SUBROUTINE CheckRule

END PROGRAM main
