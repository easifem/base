!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: OrthogonalEvalAll_ on a unit quadrangle, domainName in lower case

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle
USE OrthogonalPolynomialUtility, ONLY: OrthogonalEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: order 2, "unit" gives the same values as "BIUNIT" at 2 x - 1
BLOCK
  REAL(DFP) :: xij(2, 3), xbi(2, 3), ans1(3, 9), ans2(3, 9)
  INTEGER(I4B) :: nrow, ncol

  xij(1, :) = [0.0_DFP, 0.25_DFP, 0.9_DFP]
  xij(2, :) = [0.5_DFP, 1.0_DFP, 0.35_DFP]
  xbi = 2.0_DFP * xij - 1.0_DFP

  CALL OrthogonalEvalAll_(order=2_I4B, elemType=Quadrangle, xij=xij, &
                          domainName="unit", basisType=poly%Legendre, &
                          ans=ans1, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 9, "unit quadrangle: nrow, ncol")

  CALL OrthogonalEvalAll_(order=2_I4B, elemType=Quadrangle, xij=xbi, &
                          domainName="BIUNIT", basisType=poly%Legendre, &
                          ans=ans2, nrow=nrow, ncol=ncol)
  CALL OK(MAXVAL(ABS(ans1 - ans2)) .LT. tol, &
          "unit quadrangle equals biunit quadrangle at mapped points")
END BLOCK

END PROGRAM main
