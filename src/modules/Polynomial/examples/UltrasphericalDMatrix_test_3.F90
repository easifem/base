!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Testing UltrasphericalDMatrix at Gauss Lobatto points for
! several lambda

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalDMatrix
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalQuadrature
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP

! Test 1: odd n, lambda below 0.5
CALL CheckDMatrix(5_I4B, -0.25_DFP, "n=5, lambda=-0.25")

! Test 2: odd n, large lambda
CALL CheckDMatrix(5_I4B, 2.5_DFP, "n=5, lambda=2.5")

! Test 3: even n, lambda=2
CALL CheckDMatrix(6_I4B, 2.0_DFP, "n=6, lambda=2.0")

! Test 4: n=1, the nodes are -1 and 1 only
CALL CheckDMatrix(1_I4B, 1.0_DFP, "n=1, lambda=1.0")

CONTAINS

! D must differentiate x**p exactly at the nodes for p = 0 to n
SUBROUTINE CheckDMatrix(n, lambda, msg)
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP), INTENT(IN) :: lambda
  CHARACTER(*), INTENT(IN) :: msg

  REAL(DFP) :: x(n + 1), w(n + 1), D(n + 1, n + 1), df(n + 1), err
  INTEGER(I4B) :: p

  CALL UltrasphericalQuadrature(n=n + 1, lambda=lambda, pt=x, wt=w, &
                                quadType=qp%GaussLobatto)
  D = UltrasphericalDMatrix(n=n, lambda=lambda, x=x, &
                            quadType=qp%GaussLobatto)

  err = MAXVAL(ABS(SUM(D, dim=2)))
  DO p = 1, n
    df = MATMUL(D, x**p)
    err = MAX(err, MAXVAL(ABS(df - p * x**(p - 1))))
  END DO
  CALL OK(err .LT. tol, "GaussLobatto, "//msg)
END SUBROUTINE CheckDMatrix

END PROGRAM main
