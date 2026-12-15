!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Testing UltrasphericalTransform_ with nodal values at Lobatto
! points

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalEvalAll
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalQuadrature
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalTransform
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalTransform_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: lambda = 1.5_DFP
REAL(DFP), PARAMETER :: expected(4) = [1.0_DFP, -2.0_DFP, 0.5_DFP, &
                                       3.0_DFP]

! Test 1: Gauss Lobatto points, as many points as modes
BLOCK
  REAL(DFP) :: x(4), w(4), PP(4, 4), ans(4)
  INTEGER(I4B) :: tsize
  CALL UltrasphericalQuadrature(n=4_I4B, lambda=lambda, pt=x, wt=w, &
                                quadType=qp%GaussLobatto)
  PP = UltrasphericalEvalAll(n=3_I4B, lambda=lambda, x=x)
  CALL UltrasphericalTransform_(n=3_I4B, lambda=lambda, &
                                coeff=MATMUL(PP, expected), x=x, w=w, &
                                quadType=qp%GaussLobatto, ans=ans, &
                                tsize=tsize)
  CALL OK(tsize .EQ. 4, "tsize is n+1")
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "GaussLobatto, 4 points")
END BLOCK

! Test 2: Gauss Lobatto points, more points than modes, no correction
BLOCK
  REAL(DFP) :: x(6), w(6), PP(6, 4), ans(4)
  INTEGER(I4B) :: tsize
  CALL UltrasphericalQuadrature(n=6_I4B, lambda=lambda, pt=x, wt=w, &
                                quadType=qp%GaussLobatto)
  PP = UltrasphericalEvalAll(n=3_I4B, lambda=lambda, x=x)
  CALL UltrasphericalTransform_(n=3_I4B, lambda=lambda, &
                                coeff=MATMUL(PP, expected), x=x, w=w, &
                                quadType=qp%GaussLobatto, ans=ans, &
                                tsize=tsize)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "GaussLobatto, 6 points")
END BLOCK

! Test 3: function form, Gauss Lobatto points
BLOCK
  REAL(DFP) :: x(4), w(4), PP(4, 4), ans(4)
  CALL UltrasphericalQuadrature(n=4_I4B, lambda=lambda, pt=x, wt=w, &
                                quadType=qp%GaussLobatto)
  PP = UltrasphericalEvalAll(n=3_I4B, lambda=lambda, x=x)
  ans = UltrasphericalTransform(n=3_I4B, lambda=lambda, &
                                coeff=MATMUL(PP, expected), x=x, w=w, &
                                quadType=qp%GaussLobatto)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "function form")
END BLOCK

END PROGRAM main
