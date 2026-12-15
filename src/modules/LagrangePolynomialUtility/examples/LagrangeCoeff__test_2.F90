!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Coefficients of one Lagrange polynomial in a preallocated array

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Triangle
USE LagrangePolynomialUtility, ONLY: EquidistancePoint
USE LagrangePolynomialUtility, ONLY: LagrangeCoeff_
USE LagrangePolynomialUtility, ONLY: LagrangeVandermonde
USE Lapack_Method, ONLY: GetLU
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: coefficients from the nodes of a line
BLOCK
  REAL(DFP) :: xij(1, 3), ans(5)
  INTEGER(I4B) :: tsize

  xij(1, :) = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
  ans = -99.0_DFP
  CALL LagrangeCoeff_(order=2_I4B, elemType=Line, i=3_I4B, xij=xij, &
                      ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 3, "Line: tsize")
  CALL OK(ALL(ABS(ans(1:3) - [0.0_DFP, 0.5_DFP, 0.5_DFP]) .LT. tol), &
          "Line: coefficients of (x + x^2) / 2")
  CALL OK(ALL(ans(4:5) .EQ. -99.0_DFP), &
          "Line: the other entries do not change")
END BLOCK

! Test 2: coefficients from the Vandermonde matrix of a triangle
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :), v(:, :), v0(:, :)
  REAL(DFP) :: ans(6), unit(6)
  INTEGER(I4B) :: tsize

  xij = EquidistancePoint(order=2_I4B, elemType=Triangle)
  v = LagrangeVandermonde(xij=xij, order=2_I4B, elemType=Triangle)
  v0 = v
  unit = 0.0_DFP
  unit(4) = 1.0_DFP
  CALL LagrangeCoeff_(order=2_I4B, elemType=Triangle, i=4_I4B, v=v, &
                      isVandermonde=.TRUE., ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 6, "Triangle: tsize")
  CALL OK(ALL(ABS(MATMUL(v, ans) - unit) .LT. tol), &
          "Triangle: V times the coefficients is a unit vector")
  CALL OK(ALL(v .EQ. v0), "Triangle: V does not change")
END BLOCK

! Test 3: coefficients from the LU decomposition of a quadrangle
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :), v(:, :), lu(:, :)
  REAL(DFP) :: ans(9), unit(9)
  INTEGER(I4B) :: ipiv(9), info, tsize, i
  LOGICAL(LGT) :: isok

  xij = EquidistancePoint(order=2_I4B, elemType=Quadrangle)
  v = LagrangeVandermonde(xij=xij, order=2_I4B, elemType=Quadrangle)
  lu = v
  CALL GetLU(A=lu, IPIV=ipiv, info=info)

  isok = .TRUE.
  DO i = 1, 9
    unit = 0.0_DFP
    unit(i) = 1.0_DFP
    CALL LagrangeCoeff_(order=2_I4B, elemType=Quadrangle, i=i, v=lu, &
                        ipiv=ipiv, ans=ans, tsize=tsize)
    isok = isok .AND. tsize .EQ. 9 .AND. &
           ALL(ABS(MATMUL(v, ans) - unit) .LT. tol)
  END DO
  CALL OK(isok, "Quadrangle: one LU decomposition serves all polynomials")
END BLOCK

! Test 4: all coefficients in a larger array
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :), v(:, :)
  REAL(DFP) :: ans(8, 8), prod(6, 6)
  INTEGER(I4B) :: nrow, ncol, i

  xij = EquidistancePoint(order=2_I4B, elemType=Triangle)
  v = LagrangeVandermonde(xij=xij, order=2_I4B, elemType=Triangle)
  ans = -99.0_DFP
  CALL LagrangeCoeff_(order=2_I4B, elemType=Triangle, xij=xij, ans=ans, &
                      nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 6 .AND. ncol .EQ. 6, "All coefficients: nrow and ncol")
  prod = MATMUL(v, ans(1:6, 1:6))
  DO i = 1, 6
    prod(i, i) = prod(i, i) - 1.0_DFP
  END DO
  CALL OK(ALL(ABS(prod) .LT. tol), "All coefficients: inverse of V")
  CALL OK(ALL(ans(7:8, :) .EQ. -99.0_DFP) .AND. &
          ALL(ans(:, 7:8) .EQ. -99.0_DFP), &
          "All coefficients: the other entries do not change")
END BLOCK
END PROGRAM main
