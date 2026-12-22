!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Gradients of the Lagrange functions of a pyramid
!
! Test 5 prints two error messages to stderr.

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Legendre
USE PyramidInterpolationUtility, ONLY: EquidistancePoint_Pyramid
USE PyramidInterpolationUtility, ONLY: LagrangeEvalAll_Pyramid
USE PyramidInterpolationUtility, ONLY: LagrangeGradientEvalAll_Pyramid
USE PyramidInterpolationUtility, ONLY: LagrangeGradientEvalAll_Pyramid_
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
! Points inside the biunit pyramid
INTEGER(I4B), PARAMETER :: np = 5
REAL(DFP), PARAMETER :: points(3, np) = 0.01_DFP * RESHAPE([REAL(DFP) :: &
                        0, 0, 25, 30, -20, 40, -75, 60, 10, 5, 15, 80, &
                        -90, -85, 5], [3, np])
INTEGER(I4B) :: order

! Test 1: order 1, first function
! 4 N = (1-x)*(1-y) - z + x*y*z/(1-z)
BLOCK
  REAL(DFP) :: ans(np, 5, 3), want(np, 3), xij(3, 5)
  xij = RefCoord_Pyramid("BIUNIT")
  ASSOCIATE (x => points(1, :), y => points(2, :), z => points(3, :))
    want(:, 1) = -(1.0_DFP - y) + y * z / (1.0_DFP - z)
    want(:, 2) = -(1.0_DFP - x) + x * z / (1.0_DFP - z)
    want(:, 3) = -1.0_DFP + x * y / (1.0_DFP - z)**2
  END ASSOCIATE
  ans = LagrangeGradientEvalAll_Pyramid(order=1_I4B, x=points, xij=xij)
  CALL OK(MAXVAL(ABS(4.0_DFP * ans(:, 1, :) - want)) .LT. tol, &
          "order 1: formula")
END BLOCK

! Test 2: central differences, and the gradients sum to 0
DO order = 1, 6
  CALL CheckGradient(order, "BIUNIT")
  CALL CheckGradient(order, "UNIT")
END DO

! Test 3: at the apex the gradient is the limit on the axis
BLOCK
  REAL(DFP) :: xij(3, 30), x(3, 2), ans(2, 30, 3)
  xij = EquidistancePoint_Pyramid(order=3_I4B, &
                                  xij=RefCoord_Pyramid("BIUNIT"))
  x = 0.0_DFP
  x(3, :) = [1.0_DFP, 1.0_DFP - 1.0E-9_DFP]
  ans = LagrangeGradientEvalAll_Pyramid(order=3_I4B, x=x, xij=xij)
  CALL OK(MAXVAL(ABS(ans(1, :, :) - ans(2, :, :))) .LT. 1.0E-5_DFP, &
          "apex: limit on the axis")
END BLOCK

! Test 4: reuse of coeff, and the subroutine changes only its part of ans
BLOCK
  REAL(DFP) :: xij(3, 14), coeff(14, 14), want(np, 14, 3), &
               ans(np + 1, 15, 4)
  INTEGER(I4B) :: dims(3)
  xij = EquidistancePoint_Pyramid(order=2_I4B, &
                                  xij=RefCoord_Pyramid("BIUNIT"))
  want = LagrangeGradientEvalAll_Pyramid(order=2_I4B, x=points, xij=xij, &
                                         coeff=coeff, firstCall=.TRUE.)
  coeff = 2.0_DFP * coeff
  ans = -7.0_DFP
  CALL LagrangeGradientEvalAll_Pyramid_(order=2_I4B, x=points, xij=xij, &
                                        ans=ans, dim1=dims(1), &
                                        dim2=dims(2), dim3=dims(3), &
                                        coeff=coeff, firstCall=.FALSE.)
  CALL OK(ALL(dims .EQ. [np, 14_I4B, 3_I4B]), "subroutine: sizes")
  CALL OK(MAXVAL(ABS(ans(1:np, 1:14, 1:3) - 2.0_DFP * want)) .LT. tol, &
          "subroutine: the second call uses the given coeff")
  CALL OK(ALL(ans(np + 1, :, :) .EQ. -7.0_DFP) .AND. &
          ALL(ans(:, 15, :) .EQ. -7.0_DFP) .AND. &
          ALL(ans(:, :, 4) .EQ. -7.0_DFP), &
          "subroutine: the rest is unchanged")
END BLOCK

! Test 5: a wrong basisType prints an error, nothing is computed
BLOCK
  REAL(DFP) :: xij(3, 5), ans(np, 5, 3)
  INTEGER(I4B) :: dims(3)
  xij = RefCoord_Pyramid("BIUNIT")
  ans = LagrangeGradientEvalAll_Pyramid(order=1_I4B, x=points, xij=xij, &
                                        basisType=Legendre)
  CALL OK(ALL(ans .EQ. 0.0_DFP), "wrong basisType, function: zeros")
  ans = -7.0_DFP
  CALL LagrangeGradientEvalAll_Pyramid_(order=1_I4B, x=points, xij=xij, &
                                        ans=ans, dim1=dims(1), &
                                        dim2=dims(2), dim3=dims(3), &
                                        basisType=Legendre)
  CALL OK(ALL(dims .EQ. 0) .AND. ALL(ans .EQ. -7.0_DFP), &
          "wrong basisType, subroutine: sizes are 0")
END BLOCK

CONTAINS

PURE FUNCTION PointsOf(refPyramid) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: refPyramid
  !! reference pyramid
  REAL(DFP) :: ans(3, np)
  !! the test points in this reference pyramid
  ans = points
  IF (refPyramid .EQ. "UNIT") ans(1:2, :) = 0.5_DFP * (1.0_DFP + ans(1:2, :))
END FUNCTION PointsOf

SUBROUTINE CheckGradient(order, refPyramid)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the functions
  CHARACTER(*), INTENT(IN) :: refPyramid
  !! reference pyramid

  REAL(DFP), PARAMETER :: h = 1.0E-5_DFP
  REAL(DFP), ALLOCATABLE :: xij(:, :), grad(:, :, :), diff(:, :)
  REAL(DFP) :: xp(3, np), xm(3, np), err
  INTEGER(I4B) :: idim

  xij = EquidistancePoint_Pyramid(order=order, &
                                  xij=RefCoord_Pyramid(refPyramid))
  grad = LagrangeGradientEvalAll_Pyramid( &
         order=order, x=PointsOf(refPyramid), xij=xij, refPyramid=refPyramid)
  err = 0.0_DFP
  DO idim = 1, 3
    xp = PointsOf(refPyramid)
    xm = xp
    xp(idim, :) = xp(idim, :) + h
    xm(idim, :) = xm(idim, :) - h
    diff = LagrangeEvalAll_Pyramid(order=order, x=xp, xij=xij, &
                                   refPyramid=refPyramid) &
           - LagrangeEvalAll_Pyramid(order=order, x=xm, xij=xij, &
                                     refPyramid=refPyramid)
    err = MAX(err, MAXVAL(ABS(grad(:, :, idim) - diff / (2.0_DFP * h))))
  END DO
  CALL OK(err .LT. 1.0E-6_DFP * MAX(1.0_DFP, MAXVAL(ABS(grad))), &
          refPyramid//", order "//ToString(order)//": differences")
  CALL OK(MAXVAL(ABS(SUM(grad, dim=2))) .LT. tol, &
          refPyramid//", order "//ToString(order)//": sum is 0")
END SUBROUTINE CheckGradient

END PROGRAM main
