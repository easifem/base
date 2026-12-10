!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing TensorProdBasisGradient_Hexahedron with a different
! order in each direction, against exact derivatives of monomials

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: &
  TensorProdBasisGradient_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: p = 1, q = 2, r = 3
INTEGER(I4B), PARAMETER :: tdof = (p + 1) * (q + 1) * (r + 1)
REAL(DFP) :: xij(3, 2), g(2, tdof, 3), expected(2, tdof, 3)
INTEGER(I4B) :: ii, a, b, c, indx

xij(:, 1) = [0.2_DFP, -0.4_DFP, 0.6_DFP]
xij(:, 2) = [-0.3_DFP, 0.5_DFP, -0.7_DFP]

! The mode x^a y^b z^c is number 1 + a + (p+1) b + (p+1) (q+1) c
DO ii = 1, 2
  DO c = 0, r
    DO b = 0, q
      DO a = 0, p
        indx = 1 + a + (p + 1) * b + (p + 1) * (q + 1) * c
        expected(ii, indx, 1) = Deriv(xij(1, ii), a) * xij(2, ii)**b &
                                * xij(3, ii)**c
        expected(ii, indx, 2) = xij(1, ii)**a * Deriv(xij(2, ii), b) &
                                * xij(3, ii)**c
        expected(ii, indx, 3) = xij(1, ii)**a * xij(2, ii)**b &
                                * Deriv(xij(3, ii), c)
      END DO
    END DO
  END DO
END DO

g = TensorProdBasisGradient_Hexahedron(p=p, q=q, r=r, xij=xij, &
                                       basisType1=poly%monomial, &
                                       basisType2=poly%monomial, &
                                       basisType3=poly%monomial)

! Test 1: every component of the gradient of every mode
CALL OK(MAXVAL(ABS(g(:, :, 1) - expected(:, :, 1))) .LT. tol, &
        "p=1,q=2,r=3: d/dx of all modes")
CALL OK(MAXVAL(ABS(g(:, :, 2) - expected(:, :, 2))) .LT. tol, &
        "p=1,q=2,r=3: d/dy of all modes")
CALL OK(MAXVAL(ABS(g(:, :, 3) - expected(:, :, 3))) .LT. tol, &
        "p=1,q=2,r=3: d/dz of all modes")

CONTAINS

! Derivative of x**n
PURE FUNCTION Deriv(x, n) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  !! point
  INTEGER(I4B), INTENT(IN) :: n
  !! power
  REAL(DFP) :: ans
  !! derivative at x

  ans = REAL(n, DFP) * x**MAX(n - 1_I4B, 0_I4B)
END FUNCTION Deriv

END PROGRAM main
