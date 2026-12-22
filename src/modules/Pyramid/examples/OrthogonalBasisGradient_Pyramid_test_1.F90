!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Gradient of the orthogonal basis of a pyramid
!
! The gradient is compared with central differences of the values.

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PyramidInterpolationUtility, ONLY: LagrangeDOF_Pyramid
USE PyramidInterpolationUtility, ONLY: OrthogonalBasis_Pyramid
USE PyramidInterpolationUtility, ONLY: OrthogonalBasisGradient_Pyramid
USE PyramidInterpolationUtility, ONLY: OrthogonalBasisGradient_Pyramid_
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Points inside the biunit pyramid
INTEGER(I4B), PARAMETER :: np = 5
REAL(DFP), PARAMETER :: points(3, np) = 0.01_DFP * RESHAPE([REAL(DFP) :: &
                        0, 0, 25, 30, -20, 40, -75, 60, 10, 5, 15, 80, &
                        -90, -85, 5], [3, np])
INTEGER(I4B) :: order

! Test 1: order 1 is 1, 4z-1, y, x and x*y/(1-z)
BLOCK
  REAL(DFP) :: ans(1, 5, 3), want(5, 3)
  want = 0.0_DFP
  want(2, 3) = 4.0_DFP
  want(3, 2) = 1.0_DFP
  want(4, 1) = 1.0_DFP
  want(5, :) = [-1.0_DFP / 3.0_DFP, 0.5_DFP, -1.0_DFP / 6.0_DFP]
  ans = OrthogonalBasisGradient_Pyramid(order=1_I4B, xij=points(:, 2:2), &
                                        refPyramid="BIUNIT")
  CALL OK(MAXVAL(ABS(ans(1, :, :) - want)) .LT. 1.0E-12_DFP, &
          "order 1: gradient")
END BLOCK

! Test 2: central differences on both reference pyramids
DO order = 0, 6
  CALL CheckDifference(order, "BIUNIT", points)
  CALL CheckDifference(order, "UNIT", ToUnit(points))
END DO

! Test 3: at the apex the gradient is the limit on the axis
BLOCK
  REAL(DFP) :: x(3, 2), ans(2, 55, 3)
  x(:, 1) = [0.0_DFP, 0.0_DFP, 1.0_DFP]
  x(:, 2) = [0.0_DFP, 0.0_DFP, 1.0_DFP - 1.0E-9_DFP]
  ans = OrthogonalBasisGradient_Pyramid(order=4_I4B, xij=x, &
                                        refPyramid="BIUNIT")
  CALL OK(MAXVAL(ABS(ans(1, :, :) - ans(2, :, :))) .LT. 1.0E-5_DFP, &
          "apex: limit on the axis")
END BLOCK

! Test 4: the subroutine changes only its part of ans
BLOCK
  REAL(DFP) :: ans(np + 1, 15, 4), want(np, 14, 3)
  INTEGER(I4B) :: dims(3)
  ans = -7.0_DFP
  CALL OrthogonalBasisGradient_Pyramid_(order=2_I4B, xij=points, &
                                        refPyramid="BIUNIT", ans=ans, &
                                        dim1=dims(1), dim2=dims(2), &
                                        dim3=dims(3))
  want = OrthogonalBasisGradient_Pyramid(order=2_I4B, xij=points, &
                                         refPyramid="BIUNIT")
  CALL OK(ALL(dims .EQ. [np, 14_I4B, 3_I4B]), "subroutine: size")
  CALL OK(MAXVAL(ABS(ans(1:np, 1:14, 1:3) - want)) .LT. 1.0E-12_DFP, &
          "subroutine: values")
  CALL OK(ALL(ans(np + 1, :, :) .EQ. -7.0_DFP) .AND. &
          ALL(ans(:, 15, :) .EQ. -7.0_DFP) .AND. &
          ALL(ans(:, :, 4) .EQ. -7.0_DFP), &
          "subroutine: the rest is unchanged")
END BLOCK

CONTAINS

PURE FUNCTION ToUnit(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:, :)
  !! points of the biunit pyramid
  REAL(DFP) :: ans(SIZE(x, 1), SIZE(x, 2))
  !! points of the unit pyramid
  ans = x
  ans(1:2, :) = 0.5_DFP * (1.0_DFP + x(1:2, :))
END FUNCTION ToUnit

SUBROUTINE CheckDifference(order, refPyramid, x)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the basis
  CHARACTER(*), INTENT(IN) :: refPyramid
  !! reference pyramid
  REAL(DFP), INTENT(IN) :: x(:, :)
  !! points in the reference pyramid

  REAL(DFP), PARAMETER :: h = 1.0E-5_DFP
  REAL(DFP), ALLOCATABLE :: grad(:, :, :), diff(:, :), xp(:, :), xm(:, :)
  REAL(DFP) :: err
  INTEGER(I4B) :: idim

  grad = OrthogonalBasisGradient_Pyramid(order=order, xij=x, &
                                         refPyramid=refPyramid)
  err = 0.0_DFP
  DO idim = 1, 3
    xp = x
    xm = x
    xp(idim, :) = x(idim, :) + h
    xm(idim, :) = x(idim, :) - h
    diff = OrthogonalBasis_Pyramid(order=order, xij=xp, &
                                   refPyramid=refPyramid) &
           - OrthogonalBasis_Pyramid(order=order, xij=xm, &
                                     refPyramid=refPyramid)
    err = MAX(err, MAXVAL(ABS(grad(:, :, idim) - diff / (2.0_DFP * h))))
  END DO
  CALL OK(SIZE(grad, 2) .EQ. LagrangeDOF_Pyramid(order=order) .AND. &
          err .LT. 1.0E-5_DFP * MAX(1.0_DFP, MAXVAL(ABS(grad))), &
          refPyramid//", order "//ToString(order)//": differences, error = " &
          //ToString(err))
END SUBROUTINE CheckDifference

END PROGRAM main
