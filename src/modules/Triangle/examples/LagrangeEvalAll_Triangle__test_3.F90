!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing LagrangeEvalAll_Triangle_ with workspace arrays that are
! larger than needed

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: EquidistancePoint_Triangle
USE TriangleInterpolationUtility, ONLY: LagrangeEvalAll_Triangle
USE TriangleInterpolationUtility, ONLY: LagrangeEvalAll_Triangle_
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: order = 2, n = 6, np = 3
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), ALLOCATABLE :: xij(:, :)
REAL(DFP) :: x(2, np), expected(np, n)
REAL(DFP) :: ans(np + 1, n + 2), coeff(n + 3, n + 3), xx(np + 2, n + 4)
INTEGER(I4B) :: degree(n + 1, 3), nrow, ncol
LOGICAL :: isok

xij = EquidistancePoint_Triangle(order=order)

x(:, 1) = [0.2_DFP, 0.3_DFP]
x(:, 2) = [0.6_DFP, 0.1_DFP]
x(:, 3) = [0.1_DFP, 0.1_DFP]

expected = LagrangeEvalAll_Triangle(order=order, x=x, xij=xij, &
                                    refTriangle="UNIT")

! Test 1: monomial basis
BLOCK
  coeff = 100.0_DFP
  xx = 100.0_DFP
  CALL LagrangeEvalAll_Triangle_(order=order, x=x, xij=xij, ans=ans, &
                                 nrow=nrow, ncol=ncol, refTriangle="UNIT", &
                                 coeff=coeff, firstCall=.TRUE., &
                                 basisType=poly%monomial, xx=xx, &
                                 degree=degree)
  isok = nrow .EQ. np .AND. ncol .EQ. n
  CALL OK(isok, "monomial: size")
  CALL OK(MAXVAL(ABS(ans(1:np, 1:n) - expected)) .LT. tol, &
          "monomial: values")
END BLOCK

! Test 2: orthogonal basis
BLOCK
  coeff = 100.0_DFP
  xx = 100.0_DFP
  CALL LagrangeEvalAll_Triangle_(order=order, x=x, xij=xij, ans=ans, &
                                 nrow=nrow, ncol=ncol, refTriangle="UNIT", &
                                 coeff=coeff, firstCall=.TRUE., &
                                 basisType=poly%orthogonal, xx=xx, &
                                 degree=degree)
  CALL OK(MAXVAL(ABS(ans(1:np, 1:n) - expected)) .LT. tol, &
          "orthogonal: values")
END BLOCK

END PROGRAM main
