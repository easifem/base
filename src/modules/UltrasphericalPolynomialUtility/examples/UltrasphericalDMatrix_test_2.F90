!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalDMatrix for Gauss and Gauss Lobatto points

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalDMatrix
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalQuadrature
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP

! Test 1: Gauss points, odd and even n
CALL CheckDMatrix(3_I4B, 0.5_DFP, qp%Gauss, "Gauss, n=3, lambda=0.5")
CALL CheckDMatrix(4_I4B, 0.5_DFP, qp%Gauss, "Gauss, n=4, lambda=0.5")
CALL CheckDMatrix(4_I4B, 1.0_DFP, qp%Gauss, "Gauss, n=4, lambda=1.0")

! Test 2: Gauss Lobatto points, lambda=0.5
CALL CheckDMatrix(3_I4B, 0.5_DFP, qp%GaussLobatto, &
                  "GaussLobatto, n=3, lambda=0.5")
CALL CheckDMatrix(4_I4B, 0.5_DFP, qp%GaussLobatto, &
                  "GaussLobatto, n=4, lambda=0.5")

! Test 3: Gauss Lobatto points, lambda other than 0.5
CALL CheckDMatrix(3_I4B, 1.0_DFP, qp%GaussLobatto, &
                  "GaussLobatto, n=3, lambda=1.0")
CALL CheckDMatrix(4_I4B, 1.5_DFP, qp%GaussLobatto, &
                  "GaussLobatto, n=4, lambda=1.5")

! Test 4: Gauss Lobatto points -1, 0, 1 with lambda=1
BLOCK
  REAL(DFP) :: x(0:2), D(0:2, 0:2)
  x = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
  D = UltrasphericalDMatrix(n=2_I4B, lambda=1.0_DFP, x=x, &
                            quadType=qp%GaussLobatto)
  CALL OK(MAXVAL(ABS(D(0, :) - [-1.5_DFP, 2.0_DFP, -0.5_DFP])) &
          .LT. tol, "GaussLobatto, n=2, first row")
  CALL OK(MAXVAL(ABS(D(1, :) - [-0.5_DFP, 0.0_DFP, 0.5_DFP])) &
          .LT. tol, "GaussLobatto, n=2, middle row")
  CALL OK(MAXVAL(ABS(D(2, :) - [0.5_DFP, -2.0_DFP, 1.5_DFP])) &
          .LT. tol, "GaussLobatto, n=2, last row")
END BLOCK

CONTAINS

! D must differentiate 1, x, x**2 and x**3 exactly at the nodes
SUBROUTINE CheckDMatrix(n, lambda, quadType, msg)
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP), INTENT(IN) :: lambda
  INTEGER(I4B), INTENT(IN) :: quadType
  CHARACTER(*), INTENT(IN) :: msg

  REAL(DFP) :: x(n + 1), w(n + 1), D(n + 1, n + 1), df(n + 1)
  INTEGER(I4B) :: p

  CALL UltrasphericalQuadrature(n=n + 1, lambda=lambda, pt=x, wt=w, &
                                quadType=quadType)
  D = UltrasphericalDMatrix(n=n, lambda=lambda, x=x, quadType=quadType)

  CALL OK(MAXVAL(ABS(SUM(D, dim=2))) .LT. tol, msg//", constant")
  DO p = 1, 3
    df = MATMUL(D, x**p)
    CALL OK(MAXVAL(ABS(df - p * x**(p - 1))) .LT. tol, &
            msg//", powers of x")
  END DO
END SUBROUTINE CheckDMatrix

END PROGRAM main
