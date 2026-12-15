!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: JacobiQuadrature with one point and with invalid input

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiQuadrature
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: alpha = 1.0_DFP, beta = 0.0_DFP

! Test 1: GaussRadauLeft, n=1, the rule is x=-1 with weight 2
BLOCK
  REAL(DFP) :: pt(1), wt(1)
  CALL JacobiQuadrature(n=1_I4B, alpha=alpha, beta=beta, pt=pt, wt=wt, &
                        quadType=qp%GaussRadauLeft)
  CALL OK(ABS(pt(1) + 1.0_DFP) .LT. tol, "GaussRadauLeft, n=1, point")
  CALL OK(ABS(wt(1) - 2.0_DFP) .LT. tol, "GaussRadauLeft, n=1, weight")
END BLOCK

! Test 2: GaussRadauRight, n=1, the rule is x=1 with weight 2
BLOCK
  REAL(DFP) :: pt(1), wt(1)
  CALL JacobiQuadrature(n=1_I4B, alpha=alpha, beta=beta, pt=pt, wt=wt, &
                        quadType=qp%GaussRadauRight)
  CALL OK(ABS(pt(1) - 1.0_DFP) .LT. tol, "GaussRadauRight, n=1, point")
  CALL OK(ABS(wt(1) - 2.0_DFP) .LT. tol, "GaussRadauRight, n=1, weight")
END BLOCK

! Test 3: GaussLobatto, n=1, prints an error and gives zeros
BLOCK
  REAL(DFP) :: pt(1), wt(1)
  pt = 99.0_DFP
  wt = 99.0_DFP
  CALL JacobiQuadrature(n=1_I4B, alpha=alpha, beta=beta, pt=pt, wt=wt, &
                        quadType=qp%GaussLobatto)
  CALL OK(pt(1) .EQ. 0.0_DFP .AND. wt(1) .EQ. 0.0_DFP, &
          "GaussLobatto, n=1, zeros")
END BLOCK

! Test 4: unsupported quadType, prints an error and gives zeros
BLOCK
  REAL(DFP) :: pt(3), wt(3)
  pt = 99.0_DFP
  wt = 99.0_DFP
  CALL JacobiQuadrature(n=3_I4B, alpha=alpha, beta=beta, pt=pt, wt=wt, &
                        quadType=qp%GaussJacobi)
  CALL OK(ALL(pt .EQ. 0.0_DFP) .AND. ALL(wt .EQ. 0.0_DFP), &
          "unsupported quadType, zeros")
END BLOCK
END PROGRAM main
