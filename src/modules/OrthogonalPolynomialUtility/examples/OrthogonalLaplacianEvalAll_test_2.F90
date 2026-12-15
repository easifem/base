!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: OrthogonalLaplacianEvalAll with higher order line names

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Triangle
USE OrthogonalPolynomialUtility, ONLY: OrthogonalLaplacianEvalAll
USE OrthogonalPolynomialUtility, ONLY: OrthogonalLaplacianEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: Line3 works; monomial x**2 has second derivative 2
BLOCK
  REAL(DFP) :: xij(1, 3)
  REAL(DFP), ALLOCATABLE :: y(:, :)

  xij(1, :) = [-0.5_DFP, 0.0_DFP, 0.5_DFP]

  y = OrthogonalLaplacianEvalAll(order=2_I4B, elemType=Line3, xij=xij, &
                                 domainName="BIUNIT", &
                                 basisType=poly%Monomial)

  CALL OK(ALL(SHAPE(y) .EQ. [3, 3]), "Line3: shape")
  CALL OK(MAXVAL(ABS(y(:, 3) - 2.0_DFP)) .LT. tol, &
          "Line3: d2/dx2 of x**2 is 2")
END BLOCK

! Test 2: an unsupported element gives sizes 0 (an error is printed)
BLOCK
  REAL(DFP) :: xij(2, 2), ans(2, 6)
  REAL(DFP), ALLOCATABLE :: y(:, :)
  INTEGER(I4B) :: nrow, ncol

  xij = 0.25_DFP

  CALL OrthogonalLaplacianEvalAll_(order=2_I4B, elemType=Triangle, &
                                   xij=xij, domainName="UNIT", &
                                   basisType=poly%Monomial, ans=ans, &
                                   nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "Triangle: nrow = ncol = 0")

  y = OrthogonalLaplacianEvalAll(order=2_I4B, elemType=Triangle, &
                                 xij=xij, domainName="UNIT", &
                                 basisType=poly%Monomial)
  CALL OK(SIZE(y) .EQ. 0, "Triangle: empty result")
END BLOCK

END PROGRAM main
