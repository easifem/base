!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Lagrange coefficients of a pyramid
!
! The coefficients refer to the orthogonal basis of the pyramid.
! Test 4 prints two error messages to stderr.

PROGRAM main
USE GE_LUMethods, ONLY: GetLU
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Legendre
USE GlobalData, ONLY: Monomial
USE GlobalData, ONLY: Orthogonal
USE PyramidInterpolationUtility, ONLY: EquidistancePoint_Pyramid
USE PyramidInterpolationUtility, ONLY: LagrangeCoeff_Pyramid
USE PyramidInterpolationUtility, ONLY: LagrangeCoeff_Pyramid_
USE PyramidInterpolationUtility, ONLY: OrthogonalBasis_Pyramid
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: n2 = 14
!! number of points of order 2
REAL(DFP) :: xij(3, 5), xij2(3, n2)

xij = RefCoord_Pyramid("BIUNIT")
xij2 = EquidistancePoint_Pyramid(order=2_I4B, xij=xij)

! Test 1: V C = I, where V is the orthogonal basis at the points
BLOCK
  REAL(DFP) :: c(n2, n2), v(n2, n2)
  INTEGER(I4B) :: ii
  c = LagrangeCoeff_Pyramid(order=2_I4B, xij=xij2)
  v = OrthogonalBasis_Pyramid(order=2_I4B, xij=xij2, refPyramid="BIUNIT")
  v = MATMUL(v, c)
  DO ii = 1, n2
    v(ii, ii) = v(ii, ii) - 1.0_DFP
  END DO
  CALL OK(MAXVAL(ABS(v)) .LT. tol, "all functions: V C = I")

  v(:, 3) = LagrangeCoeff_Pyramid(order=2_I4B, i=3_I4B, xij=xij2)
  CALL OK(MAXVAL(ABS(v(:, 3) - c(:, 3))) .LT. tol, &
          "one function: column of C")

  v = LagrangeCoeff_Pyramid(order=2_I4B, xij=xij2, basisType=Orthogonal, &
                            refPyramid="BIUNIT")
  CALL OK(ALL(v .EQ. c), "Orthogonal is the default")
  v = LagrangeCoeff_Pyramid(order=2_I4B, xij=xij2, basisType=Monomial)
  CALL OK(ALL(v .EQ. c), "Monomial gives the orthogonal basis too")
END BLOCK

! Test 2: the subroutines change only their part of ans
BLOCK
  REAL(DFP) :: c1(6), c2(6, 6), want(5, 5)
  INTEGER(I4B) :: tsize, nrow, ncol
  want = LagrangeCoeff_Pyramid(order=1_I4B, xij=xij)
  c1 = -7.0_DFP
  c2 = -7.0_DFP
  CALL LagrangeCoeff_Pyramid_(order=1_I4B, i=1_I4B, xij=xij, ans=c1, &
                              tsize=tsize)
  CALL OK(tsize .EQ. 5, "subroutine, one function: tsize")
  CALL OK(MAXVAL(ABS(c1(1:5) - want(:, 1))) .LT. tol .AND. &
          c1(6) .EQ. -7.0_DFP, "subroutine, one function: ans")
  CALL LagrangeCoeff_Pyramid_(order=1_I4B, xij=xij, ans=c2, nrow=nrow, &
                              ncol=ncol)
  CALL OK(nrow .EQ. 5 .AND. ncol .EQ. 5, &
          "subroutine, all functions: sizes")
  CALL OK(MAXVAL(ABS(c2(1:5, 1:5) - want)) .LT. tol .AND. &
          ALL(c2(6, :) .EQ. -7.0_DFP) .AND. ALL(c2(:, 6) .EQ. -7.0_DFP), &
          "subroutine, all functions: ans")
END BLOCK

! Test 3: a given Vandermonde matrix, and its LU factors; V c = e_2
BLOCK
  REAL(DFP) :: v(5, 5), lu(5, 5), c(5), want(5)
  INTEGER(I4B) :: ipiv(5), info, ii

  ! Functions 1, x, y, z and x * y, which are independent on the vertices
  DO ii = 1, 5
    v(ii, :) = [1.0_DFP, xij(1, ii), xij(2, ii), xij(3, ii), &
                xij(1, ii) * xij(2, ii)]
  END DO
  want = [0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP]

  c = LagrangeCoeff_Pyramid(order=1_I4B, i=2_I4B, v=v, &
                            isVandermonde=.TRUE.)
  CALL OK(MAXVAL(ABS(MATMUL(v, c) - want)) .LT. tol, "given V: V c = e_2")

  lu = v
  CALL GetLU(A=lu, IPIV=ipiv, info=info)
  c = LagrangeCoeff_Pyramid(order=1_I4B, i=2_I4B, v=lu, ipiv=ipiv)
  CALL OK(MAXVAL(ABS(MATMUL(v, c) - want)) .LT. tol, &
          "given LU factors: V c = e_2")
END BLOCK

! Test 4: a wrong basisType prints an error, nothing is computed
BLOCK
  REAL(DFP) :: c(5, 5)
  INTEGER(I4B) :: nrow, ncol
  c = LagrangeCoeff_Pyramid(order=1_I4B, xij=xij, basisType=Legendre)
  CALL OK(ALL(c .EQ. 0.0_DFP), "wrong basisType, function: zeros")
  c = -7.0_DFP
  CALL LagrangeCoeff_Pyramid_(order=1_I4B, xij=xij, basisType=Legendre, &
                              ans=c, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0 .AND. ALL(c .EQ. -7.0_DFP), &
          "wrong basisType, subroutine: sizes are 0")
END BLOCK

END PROGRAM main
