!> author: Vikas Sharma, Ph.D.
! date: 2026-12-07
! summary: OrthogonalBasisGradient_Line_ passes alpha, beta and lambda.
!
! Jacobi polynomials with alpha = beta = 0 are the Legendre polynomials,
! so their gradients must agree.
! The derivative of the ultraspherical polynomial of degree 1 is
! 2 * lambda.

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LineInterpolationUtility, ONLY: OrthogonalBasisGradient_Line_
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xb(1, 3), xu(1, 3)

xb(1, :) = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
xu(1, :) = [0.25_DFP, 0.5_DFP, 0.75_DFP]

! Test 1: Jacobi(0, 0) gradient equals Legendre gradient, BIUNIT
BLOCK
  REAL(DFP) :: gj(3, 4, 1), gl(3, 4, 1)
  INTEGER(I4B) :: d1, d2, d3
  CALL OrthogonalBasisGradient_Line_( &
    order=3_I4B, xij=xb, refLine="BIUNIT", basisType=poly%Jacobi, &
    ans=gj, dim1=d1, dim2=d2, dim3=d3, alpha=0.0_DFP, beta=0.0_DFP)
  CALL OrthogonalBasisGradient_Line_( &
    order=3_I4B, xij=xb, refLine="BIUNIT", basisType=poly%Legendre, &
    ans=gl, dim1=d1, dim2=d2, dim3=d3)
  CALL OK(MAXVAL(ABS(gj - gl)) < tol, "BIUNIT: Jacobi(0,0)' = Legendre'")
END BLOCK

! Test 2: Jacobi(0, 0) gradient equals Legendre gradient, UNIT
BLOCK
  REAL(DFP) :: gj(3, 4, 1), gl(3, 4, 1)
  INTEGER(I4B) :: d1, d2, d3
  CALL OrthogonalBasisGradient_Line_( &
    order=3_I4B, xij=xu, refLine="UNIT", basisType=poly%Jacobi, &
    ans=gj, dim1=d1, dim2=d2, dim3=d3, alpha=0.0_DFP, beta=0.0_DFP)
  CALL OrthogonalBasisGradient_Line_( &
    order=3_I4B, xij=xu, refLine="UNIT", basisType=poly%Legendre, &
    ans=gl, dim1=d1, dim2=d2, dim3=d3)
  CALL OK(MAXVAL(ABS(gj - gl)) < tol, "UNIT: Jacobi(0,0)' = Legendre'")
END BLOCK

! Test 3: Jacobi(1, 1), derivative of degree 1 is (alpha + beta + 2) / 2
BLOCK
  REAL(DFP) :: gj(3, 2, 1)
  INTEGER(I4B) :: d1, d2, d3
  CALL OrthogonalBasisGradient_Line_( &
    order=1_I4B, xij=xb, refLine="BIUNIT", basisType=poly%Jacobi, &
    ans=gj, dim1=d1, dim2=d2, dim3=d3, alpha=1.0_DFP, beta=1.0_DFP)
  CALL OK(MAXVAL(ABS(gj(:, 2, 1) - 2.0_DFP)) < tol, &
          "Derivative of P1^(1,1) is 2")
END BLOCK

! Test 4: ultraspherical, derivative of degree 1 is 2 * lambda
BLOCK
  REAL(DFP) :: gu(3, 2, 1)
  INTEGER(I4B) :: d1, d2, d3
  CALL OrthogonalBasisGradient_Line_( &
    order=1_I4B, xij=xb, refLine="BIUNIT", basisType=poly%Ultraspherical, &
    ans=gu, dim1=d1, dim2=d2, dim3=d3, lambda=1.5_DFP)
  CALL OK(MAXVAL(ABS(gu(:, 2, 1) - 3.0_DFP)) < tol, &
          "Derivative of C1^(1.5) is 3")
END BLOCK

END PROGRAM main
