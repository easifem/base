!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Quadrature points of a pyramid

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PyramidInterpolationUtility, ONLY: OrthogonalBasis_Pyramid
USE PyramidInterpolationUtility, ONLY: QuadratureNumber_Pyramid
USE PyramidInterpolationUtility, ONLY: QuadraturePoint_Pyramid
USE PyramidInterpolationUtility, ONLY: QuadraturePoint_Pyramid_
USE PyramidInterpolationUtility, ONLY: TensorQuadraturePoint_Pyramid
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: gl = qp%GaussLegendre
INTEGER(I4B) :: order

! Test 1: exact for polynomials up to the order
DO order = 0, 9
  CALL CheckMonomials(order, gl, "BIUNIT")
  CALL CheckMonomials(order, gl, "UNIT")
END DO
CALL CheckMonomials(5_I4B, qp%GaussLegendreLobatto, "BIUNIT")
CALL CheckMonomials(6_I4B, qp%GaussLegendreRadauLeft, "UNIT")

! Test 2: exact for products of the orthogonal basis, which is rational
DO order = 0, 5
  CALL CheckMassMatrix(order)
END DO

! Test 3: one point in each direction, z = 1/4 is the centroid
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :)
  q = QuadraturePoint_Pyramid(nips=[1_I4B], quadType=gl, &
                              refPyramid="BIUNIT")
  CALL OK(ALL(SHAPE(q) .EQ. [4, 1]), "nips: size")
  CALL OK(MAXVAL(ABS(q(:, 1) - [0.0_DFP, 0.0_DFP, 0.25_DFP, &
                                4.0_DFP / 3.0_DFP])) .LT. tol, &
          "nips: centroid and volume")
END BLOCK

! Test 4: points inside, positive weights, no point on the apex
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :)
  q = QuadraturePoint_Pyramid(order=8_I4B, quadType=gl, &
                              refPyramid="BIUNIT")
  CALL OK(ALL(q(3, :) .GT. 0.0_DFP) .AND. ALL(q(3, :) .LT. 1.0_DFP) .AND. &
          ALL(ABS(q(1, :)) .LT. 1.0_DFP - q(3, :)) .AND. &
          ALL(ABS(q(2, :)) .LT. 1.0_DFP - q(3, :)), "points are inside")
  CALL OK(ALL(q(4, :) .GT. 0.0_DFP), "weights are positive")
END BLOCK

! Test 5: pyramids given by their vertices
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :), want(:, :)
  REAL(DFP) :: xij(3, 5)

  xij = RefCoord_Pyramid("UNIT")
  want = QuadraturePoint_Pyramid(order=3_I4B, quadType=gl, &
                                 refPyramid="UNIT")
  q = QuadraturePoint_Pyramid(order=3_I4B, quadType=gl, &
                              refPyramid="BIUNIT", xij=xij)
  CALL OK(MAXVAL(ABS(q - want)) .LT. tol, "xij: vertices of the unit pyramid")

  ! base 2 by 3, height 4, apex above the origin; the volume is 8
  xij(:, 1) = [0.0_DFP, 0.0_DFP, 1.0_DFP]
  xij(:, 2) = [2.0_DFP, 0.0_DFP, 1.0_DFP]
  xij(:, 3) = [2.0_DFP, 3.0_DFP, 1.0_DFP]
  xij(:, 4) = [0.0_DFP, 3.0_DFP, 1.0_DFP]
  xij(:, 5) = [0.0_DFP, 0.0_DFP, 5.0_DFP]
  q = QuadraturePoint_Pyramid(order=1_I4B, quadType=gl, &
                              refPyramid="BIUNIT", xij=xij)
  CALL OK(ABS(SUM(q(4, :)) - 8.0_DFP) .LT. tol, "xij: volume")
  ! centroid: 3/4 of the centroid of the base plus 1/4 of the apex
  CALL OK(MAXVAL(ABS(MATMUL(q(1:3, :), q(4, :)) / 8.0_DFP &
                     - [0.75_DFP, 1.125_DFP, 2.0_DFP])) .LT. tol, &
          "xij: centroid")

  ! trapezoidal base of area 4.5; the other orientation, same volume 6
  xij(:, 3) = [1.0_DFP, 3.0_DFP, 1.0_DFP]
  xij = xij(:, [1, 4, 3, 2, 5])
  q = QuadraturePoint_Pyramid(order=2_I4B, quadType=gl, &
                              refPyramid="BIUNIT", xij=xij)
  CALL OK(ABS(SUM(q(4, :)) - 6.0_DFP) .LT. tol, "xij: trapezoidal base")
END BLOCK

! Test 6: tensor forms, number of points, and the subroutines
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :), want(:, :)
  REAL(DFP) :: ans(5, 25)
  INTEGER(I4B) :: nrow, ncol

  want = QuadraturePoint_Pyramid(order=2_I4B, quadType=gl, &
                                 refPyramid="BIUNIT")
  CALL OK(SIZE(want, 2) .EQ. &
          QuadratureNumber_Pyramid(p=2_I4B, q=2_I4B, r=2_I4B, &
                                   quadType1=gl, quadType2=gl), &
          "number of points")
  q = TensorQuadraturePoint_Pyramid(order=2_I4B, quadType=gl, &
                                    refPyramid="BIUNIT")
  CALL OK(ALL(SHAPE(q) .EQ. [4, 8]) .AND. ALL(q .EQ. want), "tensor: order")

  ans = -7.0_DFP
  CALL QuadraturePoint_Pyramid_(order=2_I4B, quadType=gl, &
                                refPyramid="BIUNIT", ans=ans, nrow=nrow, &
                                ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 8 .AND. &
          ALL(ans(1:4, 1:8) .EQ. want), "subroutine: order")
  CALL OK(ALL(ans(5, :) .EQ. -7.0_DFP) .AND. &
          ALL(ans(:, 9:) .EQ. -7.0_DFP), "subroutine: the rest is unchanged")
  CALL QuadraturePoint_Pyramid_(nips=[2_I4B], quadType=gl, &
                                refPyramid="BIUNIT", ans=ans, nrow=nrow, &
                                ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 8 .AND. &
          ALL(ans(1:4, 1:8) .EQ. want), "subroutine: nips")

  ! 3 by 2 by 4 points, exact for x^4 * y^2 * z only if x has 3 points
  q = TensorQuadraturePoint_Pyramid(nipsx=[3_I4B], nipsy=[2_I4B], &
                                    nipsz=[4_I4B], quadType=gl, &
                                    refPyramid="BIUNIT")
  CALL OK(ALL(SHAPE(q) .EQ. [4, 24]), "tensor: size")
  CALL OK(ABS(SUM(q(1, :)**4 * q(2, :)**2 * q(3, :) * q(4, :)) &
              - Exact(4_I4B, 2_I4B, 1_I4B)) .LT. tol, "tensor: integral")

  ! the same rule from the orders
  CALL QuadraturePoint_Pyramid_(p=4_I4B, q=2_I4B, r=7_I4B, quadType1=gl, &
                                quadType2=gl, refPyramid="BIUNIT", ans=ans, &
                                nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 24 .AND. &
          ALL(ans(1:4, 1:24) .EQ. q), "subroutine: p, q, r")
END BLOCK

CONTAINS

! Integral of x^i * y^j * z^k on the biunit pyramid
PURE FUNCTION Exact(i, j, k) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: i, j, k
  !! powers of x, y and z
  REAL(DFP) :: ans
  !! integral

  ans = 0.0_DFP
  IF (MOD(i, 2_I4B) .NE. 0 .OR. MOD(j, 2_I4B) .NE. 0) RETURN
  ans = 4.0_DFP / REAL((i + 1) * (j + 1), DFP) * EXP( &
        LOG_GAMMA(REAL(k + 1, DFP)) + LOG_GAMMA(REAL(i + j + 3, DFP)) &
        - LOG_GAMMA(REAL(i + j + k + 4, DFP)))
END FUNCTION Exact

! For the unit pyramid the test functions use 2x-1 and 2y-1
SUBROUTINE CheckMonomials(order, quadType, refPyramid)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the rule
  INTEGER(I4B), INTENT(IN) :: quadType
  !! quadrature type
  CHARACTER(*), INTENT(IN) :: refPyramid
  !! reference pyramid

  REAL(DFP), ALLOCATABLE :: q(:, :)
  REAL(DFP) :: err, scale
  INTEGER(I4B) :: i, j, k

  q = QuadraturePoint_Pyramid(order=order, quadType=quadType, &
                              refPyramid=refPyramid)
  scale = 1.0_DFP
  IF (refPyramid .EQ. "UNIT") THEN
    q(1:2, :) = 2.0_DFP * q(1:2, :) - 1.0_DFP
    scale = 0.25_DFP
  END IF

  err = 0.0_DFP
  DO i = 0, order
    DO j = 0, order - i
      DO k = 0, order - i - j
        err = MAX(err, ABS(SUM(q(1, :)**i * q(2, :)**j * q(3, :)**k &
                               * q(4, :)) - scale * Exact(i, j, k)))
      END DO
    END DO
  END DO
  CALL OK(err .LT. tol, refPyramid//", order "//ToString(order)// &
          ", type "//ToString(quadType)//": monomials")
END SUBROUTINE CheckMonomials

! The rule of order 2p gives the diagonal mass matrix of the basis
SUBROUTINE CheckMassMatrix(order)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the basis

  REAL(DFP), ALLOCATABLE :: q(:, :), phi(:, :), mass(:, :)
  INTEGER(I4B) :: i, j, k, m, ii

  q = QuadraturePoint_Pyramid(order=2_I4B * order, quadType=gl, &
                              refPyramid="BIUNIT")
  phi = OrthogonalBasis_Pyramid(order=order, xij=q(1:3, :), &
                                refPyramid="BIUNIT")
  mass = MATMUL(TRANSPOSE(phi), SPREAD(q(4, :), 2, SIZE(phi, 2)) * phi)

  ii = 0
  DO i = 0, order
    DO j = 0, order
      m = MAX(i, j)
      DO k = 0, order - m
        ii = ii + 1
        mass(ii, ii) = mass(ii, ii) - 4.0_DFP / REAL( &
                       (2 * i + 1) * (2 * j + 1) * (2 * k + 2 * m + 3), DFP)
      END DO
    END DO
  END DO
  CALL OK(ii .EQ. SIZE(mass, 1) .AND. MAXVAL(ABS(mass)) .LT. tol, &
          "basis of order "//ToString(order)//": mass matrix")
END SUBROUTINE CheckMassMatrix

END PROGRAM main
