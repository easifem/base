!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing that TensorProdBasis_Quadrangle uses basisType2 and its
! parameters in the y direction

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadrangleInterpolationUtility, ONLY: OrthogonalBasis_Quadrangle
USE QuadrangleInterpolationUtility, ONLY: TensorProdBasis_Quadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: xij(2, 3)

xij(:, 1) = [0.2_DFP, -0.4_DFP]
xij(:, 2) = [-0.3_DFP, 0.5_DFP]
xij(:, 3) = [0.7_DFP, 0.9_DFP]

! Test 1: Legendre in x and monomials in y, p=2, q=2
BLOCK
  REAL(DFP) :: v(3, 9), e(3, 9)

  v = TensorProdBasis_Quadrangle(p=2_I4B, q=2_I4B, xij=xij, &
                                 basisType1=poly%legendre, &
                                 basisType2=poly%monomial)
  e = LegendreMonomial(xij)
  CALL OK(MAXVAL(ABS(v - e)) .LT. tol, "Legendre in x, monomial in y")

  v = OrthogonalBasis_Quadrangle(p=2_I4B, q=2_I4B, xij=xij, &
                                 basisType1=poly%legendre, &
                                 basisType2=poly%monomial)
  CALL OK(MAXVAL(ABS(v - e)) .LT. tol, "OrthogonalBasis alias")
END BLOCK

! Test 2: Legendre in x and Jacobi(1, 2) in y, p=1, q=1
! P1(y) = (alpha + 1) + (alpha + beta + 2) * (y - 1) / 2 = (5 y - 1) / 2
BLOCK
  REAL(DFP) :: v(3, 4), py(3)

  v = TensorProdBasis_Quadrangle(p=1_I4B, q=1_I4B, xij=xij, &
                                 basisType1=poly%legendre, &
                                 basisType2=poly%jacobi, &
                                 alpha2=1.0_DFP, beta2=2.0_DFP)
  py = 0.5_DFP * (5.0_DFP * xij(2, :) - 1.0_DFP)
  CALL OK(MAXVAL(ABS(v(:, 2) - xij(1, :))) .LT. tol, "mode (1, 0) is x")
  CALL OK(MAXVAL(ABS(v(:, 3) - py)) .LT. tol, "mode (0, 1) is Jacobi P1(y)")
  CALL OK(MAXVAL(ABS(v(:, 4) - xij(1, :) * py)) .LT. tol, &
          "mode (1, 1) is x * P1(y)")
END BLOCK

! Test 3: points given as a grid, y varies fastest
BLOCK
  REAL(DFP) :: x(2), y(3), pts(2, 6), v(6, 9)
  INTEGER(I4B) :: ii, jj

  x = [-0.5_DFP, 0.25_DFP]
  y = [-0.8_DFP, 0.1_DFP, 0.6_DFP]
  DO ii = 1, 2
    DO jj = 1, 3
      pts(1, 3 * (ii - 1) + jj) = x(ii)
      pts(2, 3 * (ii - 1) + jj) = y(jj)
    END DO
  END DO

  v = TensorProdBasis_Quadrangle(p=2_I4B, q=2_I4B, x=x, y=y, &
                                 basisType1=poly%legendre, &
                                 basisType2=poly%monomial)
  CALL OK(MAXVAL(ABS(v - LegendreMonomial(pts))) .LT. tol, &
          "grid form: Legendre in x, monomial in y")
END BLOCK

CONTAINS

! Column 3*k2+k1+1 holds P_k1(x) * y^k2
FUNCTION LegendreMonomial(pts) RESULT(ans)
  REAL(DFP), INTENT(IN) :: pts(:, :)
  !! points, one per column
  REAL(DFP) :: ans(SIZE(pts, 2), 9)
  !! expected basis values

  REAL(DFP) :: yk(SIZE(pts, 2))
  INTEGER(I4B) :: k2

  yk = 1.0_DFP
  DO k2 = 0, 2
    ans(:, 3 * k2 + 1) = yk
    ans(:, 3 * k2 + 2) = pts(1, :) * yk
    ans(:, 3 * k2 + 3) = 0.5_DFP * (3.0_DFP * pts(1, :)**2 - 1.0_DFP) * yk
    yk = yk * pts(2, :)
  END DO
END FUNCTION LegendreMonomial

END PROGRAM main
