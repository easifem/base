!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Lagrange coefficients of a pyramid
!
! The forms that build the Vandermonde matrix from the points are not
! implemented. They print an error to stderr and set the sizes to 0.
! The forms that get the Vandermonde matrix work.

PROGRAM main
USE GE_LUMethods, ONLY: GetLU
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PyramidInterpolationUtility, ONLY: LagrangeCoeff_Pyramid
USE PyramidInterpolationUtility, ONLY: LagrangeCoeff_Pyramid_
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: xij(3, 5)

xij = RefCoord_Pyramid("BIUNIT")

! Test 1: the functions return zeros
BLOCK
  REAL(DFP) :: c1(5), c2(5, 5)
  c1 = -7.0_DFP
  c2 = -7.0_DFP
  c1 = LagrangeCoeff_Pyramid(order=1_I4B, i=1_I4B, xij=xij)
  CALL OK(ALL(c1 .EQ. 0.0_DFP), "function, one polynomial: zeros")
  c2 = LagrangeCoeff_Pyramid(order=1_I4B, xij=xij)
  CALL OK(ALL(c2 .EQ. 0.0_DFP), "function, all polynomials: zeros")
END BLOCK

! Test 2: the subroutines set the sizes to 0 and do not change ans
BLOCK
  REAL(DFP) :: c1(5), c2(5, 5)
  INTEGER(I4B) :: tsize, nrow, ncol
  c1 = -7.0_DFP
  c2 = -7.0_DFP
  CALL LagrangeCoeff_Pyramid_(order=1_I4B, i=1_I4B, xij=xij, ans=c1, &
                              tsize=tsize)
  CALL OK(tsize .EQ. 0, "subroutine, one polynomial: tsize is 0")
  CALL OK(ALL(c1 .EQ. -7.0_DFP), &
          "subroutine, one polynomial: ans is unchanged")
  CALL LagrangeCoeff_Pyramid_(order=1_I4B, xij=xij, ans=c2, nrow=nrow, &
                              ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, &
          "subroutine, all polynomials: sizes are 0")
  CALL OK(ALL(c2 .EQ. -7.0_DFP), &
          "subroutine, all polynomials: ans is unchanged")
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

END PROGRAM main
