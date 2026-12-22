!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Values and orthogonality of the orthogonal basis of a pyramid

PROGRAM main
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LineInterpolationUtility, ONLY: QuadraturePoint_Line
USE PyramidInterpolationUtility, ONLY: LagrangeDOF_Pyramid
USE PyramidInterpolationUtility, ONLY: OrthogonalBasis_Pyramid
USE PyramidInterpolationUtility, ONLY: OrthogonalBasis_Pyramid_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
INTEGER(I4B) :: order

! Test 1: order 1 is 1, 4z-1, y, x and x*y/(1-z)
BLOCK
  REAL(DFP) :: x(3, 1), ans(1, 5), want(5)
  x(:, 1) = [0.3_DFP, -0.2_DFP, 0.4_DFP]
  want = [1.0_DFP, 0.6_DFP, -0.2_DFP, 0.3_DFP, -0.1_DFP]
  ans = OrthogonalBasis_Pyramid(order=1_I4B, xij=x, refPyramid="BIUNIT")
  CALL OK(MAXVAL(ABS(ans(1, :) - want)) .LT. tol, "order 1: values")
END BLOCK

! Test 2: the subroutine changes only its part of ans
BLOCK
  REAL(DFP) :: x(3, 2), ans(3, 15), want(2, 14)
  INTEGER(I4B) :: nrow, ncol
  x = 0.1_DFP
  ans = -7.0_DFP
  CALL OrthogonalBasis_Pyramid_(order=2_I4B, xij=x, refPyramid="BIUNIT", &
                                ans=ans, nrow=nrow, ncol=ncol)
  want = OrthogonalBasis_Pyramid(order=2_I4B, xij=x, refPyramid="BIUNIT")
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 14, "subroutine: size")
  CALL OK(MAXVAL(ABS(ans(1:2, 1:14) - want)) .LT. tol, "subroutine: values")
  CALL OK(ALL(ans(3, :) .EQ. -7.0_DFP) .AND. &
          ALL(ans(:, 15) .EQ. -7.0_DFP), "subroutine: the rest is unchanged")
END BLOCK

! Test 3: the functions are finite and continuous at the apex
BLOCK
  REAL(DFP), PARAMETER :: h = 1.0E-9_DFP
  REAL(DFP) :: x(3, 2), ans(2, 55)
  x(:, 1) = [0.0_DFP, 0.0_DFP, 1.0_DFP]
  x(:, 2) = [h, -0.5_DFP * h, 1.0_DFP - h]
  ans = OrthogonalBasis_Pyramid(order=4_I4B, xij=x, refPyramid="BIUNIT")
  CALL OK(MAXVAL(ABS(ans(1, :) - ans(2, :))) .LT. 1.0E-6_DFP, &
          "apex: the values are continuous")
END BLOCK

! Test 4: orthogonality on both reference pyramids
DO order = 0, 6
  CALL CheckGram(order, "BIUNIT", 1.0_DFP)
  CALL CheckGram(order, "UNIT", 0.25_DFP)
END DO

CONTAINS

SUBROUTINE CheckGram(order, refPyramid, volume)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the basis
  CHARACTER(*), INTENT(IN) :: refPyramid
  !! reference pyramid
  REAL(DFP), INTENT(IN) :: volume
  !! volume divided by the volume of the biunit pyramid

  REAL(DFP), ALLOCATABLE :: line(:, :), x(:, :), w(:), phi(:, :), &
                            gram(:, :), want(:, :)
  INTEGER(I4B) :: n, a, b, c, ip, ii, jj, kk, mm, cnt, tdof
  REAL(DFP) :: z
  LOGICAL(LGT) :: isok

  ! The integrand has degree 2 * order in x/(1-z) and y/(1-z), and degree
  ! 2 * order + 2 in z with the jacobian (1-z)**2
  line = QuadraturePoint_Line(order=2_I4B * order + 2_I4B, &
                              quadType=qpopt%GaussLegendre, &
                              layout="INCREASING")
  n = SIZE(line, 2)
  tdof = LagrangeDOF_Pyramid(order=order)
  ALLOCATE (x(3, n**3), w(n**3), want(tdof, tdof))
  ip = 0
  DO c = 1, n
    z = 0.5_DFP * (1.0_DFP + line(1, c))
    DO b = 1, n
      DO a = 1, n
        ip = ip + 1
        x(:, ip) = [line(1, a) * (1.0_DFP - z), &
                    line(1, b) * (1.0_DFP - z), z]
        w(ip) = 0.5_DFP * volume * line(2, a) * line(2, b) * line(2, c) &
                * (1.0_DFP - z)**2
      END DO
    END DO
  END DO
  IF (refPyramid .EQ. "UNIT") x(1:2, :) = 0.5_DFP * (1.0_DFP + x(1:2, :))

  phi = OrthogonalBasis_Pyramid(order=order, xij=x, refPyramid=refPyramid)
  gram = MATMUL(TRANSPOSE(phi), SPREAD(w, 2, tdof) * phi)

  want = 0.0_DFP
  cnt = 0
  DO ii = 0, order
    DO jj = 0, order
      mm = MAX(ii, jj)
      DO kk = 0, order - mm
        cnt = cnt + 1
        want(cnt, cnt) = volume * 4.0_DFP / REAL((2 * ii + 1) &
                              * (2 * jj + 1) * (2 * kk + 2 * mm + 3), DFP)
      END DO
    END DO
  END DO

  isok = SIZE(phi, 2) .EQ. tdof .AND. cnt .EQ. tdof
  CALL OK(isok, refPyramid//", order "//ToString(order)//": size")
  CALL OK(MAXVAL(ABS(gram - want)) .LT. tol, &
          refPyramid//", order "//ToString(order)//": orthogonal")
END SUBROUTINE CheckGram

END PROGRAM main
