!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing JacobiQuadrature for all quadrature types with
!          alpha /= beta

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Gauss
USE GlobalData, ONLY: GaussLobatto
USE GlobalData, ONLY: GaussRadau
USE GlobalData, ONLY: GaussRadauLeft
USE GlobalData, ONLY: GaussRadauRight
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiQuadrature
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: alpha = 1.0_DFP, beta = 0.0_DFP
! moments(k) is the integral of (1-x) * x**k on [-1, 1]
REAL(DFP) :: moments(0:5)

moments = [2.0_DFP, -2.0_DFP / 3.0_DFP, 2.0_DFP / 3.0_DFP, &
           -0.4_DFP, 0.4_DFP, -2.0_DFP / 7.0_DFP]

! Test 1: Gauss rule is exact up to degree 2n - 1
BLOCK
  REAL(DFP) :: pt(n), wt(n)
  CALL JacobiQuadrature(n=n, alpha=alpha, beta=beta, pt=pt, wt=wt, &
                        quadType=Gauss)
  CALL OK(MomentError(pt, wt, 5_I4B) .LT. tol, "Gauss, exactness")
END BLOCK

! Test 2: GaussRadauLeft is exact up to degree 2n - 2 and contains -1
BLOCK
  REAL(DFP) :: pt(n), wt(n), pt2(n)
  CALL JacobiQuadrature(n=n, alpha=alpha, beta=beta, pt=pt, wt=wt, &
                        quadType=GaussRadauLeft)
  CALL OK(MomentError(pt, wt, 4_I4B) .LT. tol, &
          "GaussRadauLeft, exactness")
  CALL OK(ABS(MINVAL(pt) + 1.0_DFP) .LT. tol, &
          "GaussRadauLeft, contains -1")
  CALL JacobiQuadrature(n=n, alpha=alpha, beta=beta, pt=pt2, &
                        quadType=GaussRadau)
  CALL OK(MAXVAL(ABS(pt - pt2)) .LT. tol, &
          "GaussRadau without wt has the points of GaussRadauLeft")
END BLOCK

! Test 3: GaussRadauRight is exact up to degree 2n - 2 and contains 1
BLOCK
  REAL(DFP) :: pt(n), wt(n)
  CALL JacobiQuadrature(n=n, alpha=alpha, beta=beta, pt=pt, wt=wt, &
                        quadType=GaussRadauRight)
  CALL OK(MomentError(pt, wt, 4_I4B) .LT. tol, &
          "GaussRadauRight, exactness")
  CALL OK(ABS(MAXVAL(pt) - 1.0_DFP) .LT. tol, &
          "GaussRadauRight, contains 1")
END BLOCK

! Test 4: GaussLobatto is exact up to degree 2n - 3
BLOCK
  REAL(DFP) :: pt(n), wt(n)
  CALL JacobiQuadrature(n=n, alpha=alpha, beta=beta, pt=pt, wt=wt, &
                        quadType=GaussLobatto)
  CALL OK(MomentError(pt, wt, 3_I4B) .LT. tol, &
          "GaussLobatto, exactness")
  CALL OK(ABS(MINVAL(pt) + 1.0_DFP) .LT. tol .AND. &
          ABS(MAXVAL(pt) - 1.0_DFP) .LT. tol, &
          "GaussLobatto, contains -1 and 1")
END BLOCK

! Test 5: one point rules
BLOCK
  REAL(DFP) :: pt(1), wt(1)
  CALL JacobiQuadrature(n=1_I4B, alpha=alpha, beta=beta, pt=pt, wt=wt, &
                        quadType=Gauss)
  CALL OK(MomentError(pt, wt, 1_I4B) .LT. tol, "Gauss, n=1")
  CALL JacobiQuadrature(n=1_I4B, alpha=alpha, beta=beta, pt=pt, wt=wt, &
                        quadType=GaussRadauLeft)
  CALL OK(ABS(pt(1) + 1.0_DFP) .LT. tol, "GaussRadauLeft, n=1, point")
  CALL OK(ABS(wt(1) - 2.0_DFP) .LT. tol, "GaussRadauLeft, n=1, weight")
END BLOCK

CONTAINS

! Returns the largest error in the moments of degree 0 to degree
FUNCTION MomentError(pt, wt, degree) RESULT(ans)
  REAL(DFP), INTENT(IN) :: pt(:)
  REAL(DFP), INTENT(IN) :: wt(:)
  INTEGER(I4B), INTENT(IN) :: degree
  REAL(DFP) :: ans
  INTEGER(I4B) :: ii

  ans = ABS(SUM(wt) - moments(0))
  DO ii = 1, degree
    ans = MAX(ans, ABS(SUM(wt * pt**ii) - moments(ii)))
  END DO
END FUNCTION MomentError

END PROGRAM main
