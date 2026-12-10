!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: UltrasphericalQuadrature with one point and with invalid
!          input

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalQuadrature
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! lambda = 0.5 gives the weight w(x) = 1, its integral is 2
REAL(DFP), PARAMETER :: lambda = 0.5_DFP

! Test 1: GaussRadauLeft, n=1, the rule is x=-1 with weight 2
BLOCK
  REAL(DFP) :: pt(1), wt(1)
  CALL UltrasphericalQuadrature(n=1_I4B, lambda=lambda, pt=pt, wt=wt, &
                                quadType=qp%GaussRadauLeft)
  CALL OK(ABS(pt(1) + 1.0_DFP) .LT. tol, "GaussRadauLeft, n=1, point")
  CALL OK(ABS(wt(1) - 2.0_DFP) .LT. tol, "GaussRadauLeft, n=1, weight")
END BLOCK

! Test 2: GaussLobatto, n=1, prints an error and gives zeros
BLOCK
  REAL(DFP) :: pt(1), wt(1)
  pt = 99.0_DFP
  wt = 99.0_DFP
  CALL UltrasphericalQuadrature(n=1_I4B, lambda=lambda, pt=pt, wt=wt, &
                                quadType=qp%GaussLobatto)
  CALL OK(pt(1) .EQ. 0.0_DFP .AND. wt(1) .EQ. 0.0_DFP, &
          "GaussLobatto, n=1, zeros")
END BLOCK

! Test 3: unsupported quadType, prints an error and gives zeros
BLOCK
  REAL(DFP) :: pt(3), wt(3)
  pt = 99.0_DFP
  wt = 99.0_DFP
  CALL UltrasphericalQuadrature(n=3_I4B, lambda=lambda, pt=pt, wt=wt, &
                                quadType=qp%GaussUltraSpherical)
  CALL OK(ALL(pt .EQ. 0.0_DFP) .AND. ALL(wt .EQ. 0.0_DFP), &
          "unsupported quadType, zeros")
END BLOCK
END PROGRAM main
