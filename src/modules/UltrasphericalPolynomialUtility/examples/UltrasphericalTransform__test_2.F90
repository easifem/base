!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalTransform_ with stored basis values

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalEvalAll
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalQuadrature
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalTransform_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
REAL(DFP), PARAMETER :: expected(3) = [1.0_DFP, -2.0_DFP, 0.5_DFP]

! Test 1: Gauss points, as many points as modes
BLOCK
  REAL(DFP) :: x(3), w(3), PP(3, 3), ans(3)
  INTEGER(I4B) :: tsize
  CALL UltrasphericalQuadrature(n=3_I4B, lambda=lambda, pt=x, wt=w, &
                                quadType=qp%Gauss)
  PP = UltrasphericalEvalAll(n=2_I4B, lambda=lambda, x=x)
  CALL UltrasphericalTransform_(n=2_I4B, lambda=lambda, &
                                coeff=MATMUL(PP, expected), PP=PP, w=w, &
                                quadType=qp%Gauss, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 3, "tsize is n+1")
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "Gauss, 3 points")
END BLOCK

! Test 2: Gauss points, more points than modes
BLOCK
  REAL(DFP) :: x(5), w(5), PP(5, 3), ans(3)
  INTEGER(I4B) :: tsize
  CALL UltrasphericalQuadrature(n=5_I4B, lambda=lambda, pt=x, wt=w, &
                                quadType=qp%Gauss)
  PP = UltrasphericalEvalAll(n=2_I4B, lambda=lambda, x=x)
  CALL UltrasphericalTransform_(n=2_I4B, lambda=lambda, &
                                coeff=MATMUL(PP, expected), PP=PP, w=w, &
                                quadType=qp%Gauss, ans=ans, tsize=tsize)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "Gauss, 5 points")
END BLOCK

! Test 3: Gauss Lobatto points, the last norm needs a correction
BLOCK
  REAL(DFP) :: x(3), w(3), PP(3, 3), ans(3)
  INTEGER(I4B) :: tsize
  CALL UltrasphericalQuadrature(n=3_I4B, lambda=lambda, pt=x, wt=w, &
                                quadType=qp%GaussLobatto)
  PP = UltrasphericalEvalAll(n=2_I4B, lambda=lambda, x=x)
  CALL UltrasphericalTransform_(n=2_I4B, lambda=lambda, &
                                coeff=MATMUL(PP, expected), PP=PP, w=w, &
                                quadType=qp%GaussLobatto, ans=ans, &
                                tsize=tsize)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "GaussLobatto, 3 points")
END BLOCK

! Test 4: Gauss Lobatto points, more points than modes, no correction
BLOCK
  REAL(DFP) :: x(5), w(5), PP(5, 3), ans(3)
  INTEGER(I4B) :: tsize
  CALL UltrasphericalQuadrature(n=5_I4B, lambda=lambda, pt=x, wt=w, &
                                quadType=qp%GaussLobatto)
  PP = UltrasphericalEvalAll(n=2_I4B, lambda=lambda, x=x)
  CALL UltrasphericalTransform_(n=2_I4B, lambda=lambda, &
                                coeff=MATMUL(PP, expected), PP=PP, w=w, &
                                quadType=qp%GaussLobatto, ans=ans, &
                                tsize=tsize)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "GaussLobatto, 5 points")
END BLOCK
END PROGRAM main
