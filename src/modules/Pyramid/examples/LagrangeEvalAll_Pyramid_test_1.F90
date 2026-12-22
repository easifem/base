!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Lagrange functions of a pyramid
!
! Test 6 prints error messages to stderr.

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Legendre
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Orthogonal
USE PyramidInterpolationUtility, ONLY: EquidistancePoint_Pyramid
USE PyramidInterpolationUtility, ONLY: FacetConnectivity_Pyramid
USE PyramidInterpolationUtility, ONLY: LagrangeEvalAll_Pyramid
USE PyramidInterpolationUtility, ONLY: LagrangeEvalAll_Pyramid_
USE QuadrangleInterpolationUtility, ONLY: LagrangeEvalAll_Quadrangle
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: LagrangeEvalAll_Triangle
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
! Points inside the biunit pyramid
INTEGER(I4B), PARAMETER :: np = 5
REAL(DFP), PARAMETER :: points(3, np) = 0.01_DFP * RESHAPE([REAL(DFP) :: &
                        0, 0, 25, 30, -20, 40, -75, 60, 10, 5, 15, 80, &
                        -90, -85, 5], [3, np])
INTEGER(I4B) :: order

! Test 1: order 1 on the biunit pyramid, r = x*y*z/(1-z)
BLOCK
  REAL(DFP) :: ans(np, 5), want(np, 5), xij(3, 5), r(np)
  xij = RefCoord_Pyramid("BIUNIT")
  ASSOCIATE (x => points(1, :), y => points(2, :), z => points(3, :))
    r = x * y * z / (1.0_DFP - z)
    want(:, 1) = 0.25_DFP * ((1.0_DFP - x) * (1.0_DFP - y) - z + r)
    want(:, 2) = 0.25_DFP * ((1.0_DFP + x) * (1.0_DFP - y) - z - r)
    want(:, 3) = 0.25_DFP * ((1.0_DFP + x) * (1.0_DFP + y) - z + r)
    want(:, 4) = 0.25_DFP * ((1.0_DFP - x) * (1.0_DFP + y) - z - r)
    want(:, 5) = z
  END ASSOCIATE
  ans = LagrangeEvalAll_Pyramid(order=1_I4B, x=points, xij=xij)
  CALL OK(MAXVAL(ABS(ans - want)) .LT. tol, "order 1: formula")
END BLOCK

! Tests 2 and 3: properties for each order and reference pyramid
DO order = 1, 6
  CALL CheckValues(order, "BIUNIT")
  CALL CheckValues(order, "UNIT")
  CALL CheckFaces(order)
END DO

! Test 4: reuse of coeff, and the form for one point
BLOCK
  REAL(DFP) :: xij(3, 14), coeff(14, 14), want(np, 14), ans(np, 14), &
               ans1(14)
  xij = EquidistancePoint_Pyramid(order=2_I4B, &
                                  xij=RefCoord_Pyramid("BIUNIT"))
  want = LagrangeEvalAll_Pyramid(order=2_I4B, x=points, xij=xij)
  coeff = 0.0_DFP
  ans = LagrangeEvalAll_Pyramid(order=2_I4B, x=points, xij=xij, &
                                coeff=coeff, firstCall=.TRUE.)
  CALL OK(MAXVAL(ABS(ans - want)) .LT. tol, "coeff: first call")
  ans = LagrangeEvalAll_Pyramid(order=2_I4B, x=points, xij=xij, &
                                coeff=coeff, firstCall=.FALSE.)
  CALL OK(MAXVAL(ABS(ans - want)) .LT. tol, "coeff: second call")
  coeff = 2.0_DFP * coeff
  ans1 = LagrangeEvalAll_Pyramid(order=2_I4B, x=points(:, 2), xij=xij, &
                                 coeff=coeff, firstCall=.FALSE.)
  CALL OK(MAXVAL(ABS(ans1 - 2.0_DFP * want(2, :))) .LT. tol, &
          "coeff: the second call uses the given values")
  ans1 = LagrangeEvalAll_Pyramid(order=2_I4B, x=points(:, 2), xij=xij)
  CALL OK(MAXVAL(ABS(ans1 - want(2, :))) .LT. tol, "one point")
END BLOCK

! Test 5: the subroutines change only their part of ans
BLOCK
  REAL(DFP) :: xij(3, 5), ans1(6), ans2(np + 1, 6), want(np, 5)
  INTEGER(I4B) :: tsize, nrow, ncol
  xij = RefCoord_Pyramid("BIUNIT")
  want = LagrangeEvalAll_Pyramid(order=1_I4B, x=points, xij=xij)
  ans1 = -7.0_DFP
  ans2 = -7.0_DFP
  CALL LagrangeEvalAll_Pyramid_(order=1_I4B, x=points(:, 1), xij=xij, &
                                ans=ans1, tsize=tsize)
  CALL OK(tsize .EQ. 5 .AND. ans1(6) .EQ. -7.0_DFP .AND. &
          MAXVAL(ABS(ans1(1:5) - want(1, :))) .LT. tol, &
          "subroutine, one point")
  CALL LagrangeEvalAll_Pyramid_(order=1_I4B, x=points, xij=xij, ans=ans2, &
                                nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. np .AND. ncol .EQ. 5, "subroutine, points: sizes")
  CALL OK(MAXVAL(ABS(ans2(1:np, 1:5) - want)) .LT. tol .AND. &
          ALL(ans2(np + 1, :) .EQ. -7.0_DFP) .AND. &
          ALL(ans2(:, 6) .EQ. -7.0_DFP), "subroutine, points: ans")
END BLOCK

! Test 6: a wrong basisType prints an error, nothing is computed
BLOCK
  REAL(DFP) :: xij(3, 5), ans1(5), ans2(np, 5)
  INTEGER(I4B) :: tsize
  xij = RefCoord_Pyramid("BIUNIT")
  ans2 = LagrangeEvalAll_Pyramid(order=1_I4B, x=points, xij=xij, &
                                 basisType=Legendre)
  CALL OK(ALL(ans2 .EQ. 0.0_DFP), "wrong basisType, function: zeros")
  ans1 = -7.0_DFP
  CALL LagrangeEvalAll_Pyramid_(order=1_I4B, x=points(:, 1), xij=xij, &
                                ans=ans1, tsize=tsize, basisType=Legendre)
  CALL OK(tsize .EQ. 0 .AND. ALL(ans1 .EQ. -7.0_DFP), &
          "wrong basisType, subroutine: size is 0")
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

! 1 at the own point and 0 at the others (also at the apex), the sum is 1,
! and polynomials of degree `order` are reproduced
SUBROUTINE CheckValues(order, refPyramid)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the functions
  CHARACTER(*), INTENT(IN) :: refPyramid
  !! reference pyramid

  REAL(DFP), ALLOCATABLE :: xij(:, :), val(:, :)
  REAL(DFP) :: x(3, np), err
  INTEGER(I4B) :: ii, jj, kk
  CHARACTER(:), ALLOCATABLE :: msg

  msg = refPyramid//", order "//ToString(order)//": "
  x = PointsOf(refPyramid)
  xij = EquidistancePoint_Pyramid(order=order, &
                                  xij=RefCoord_Pyramid(refPyramid))

  val = LagrangeEvalAll_Pyramid(order=order, x=xij, xij=xij, &
                                refPyramid=refPyramid)
  DO ii = 1, SIZE(val, 1)
    val(ii, ii) = val(ii, ii) - 1.0_DFP
  END DO
  CALL OK(MAXVAL(ABS(val)) .LT. tol, msg//"1 at own point, 0 at others")

  val = LagrangeEvalAll_Pyramid(order=order, x=x, xij=xij, &
                                refPyramid=refPyramid)
  CALL OK(MAXVAL(ABS(SUM(val, dim=2) - 1.0_DFP)) .LT. tol, msg//"sum is 1")

  err = 0.0_DFP
  DO ii = 0, order
    DO jj = 0, order - ii
      kk = order - ii - jj
      err = MAX(err, MAXVAL(ABS( &
                MATMUL(val, xij(1, :)**ii * xij(2, :)**jj * xij(3, :)**kk) &
                - x(1, :)**ii * x(2, :)**jj * x(3, :)**kk)))
    END DO
  END DO
  CALL OK(err .LT. tol, msg//"polynomials are reproduced")
END SUBROUTINE CheckValues

! On a face, the functions of the face points are those of the triangle or
! the quadrangle, and the other functions are zero
SUBROUTINE CheckFaces(order)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the functions

  REAL(DFP), PARAMETER :: st(2, 3) = RESHAPE([0.2_DFP, 0.3_DFP, 0.6_DFP, &
                                     0.15_DFP, 0.05_DFP, 0.9_DFP], [2, 3])
  REAL(DFP), ALLOCATABLE :: xij(:, :), val(:, :), node(:, :), face(:, :)
  INTEGER(I4B), ALLOCATABLE :: indx(:)
  REAL(DFP) :: vert(3, 5), x(3, 3), d1(3), d2(3), v0(3), normal(3), g, r(2)
  INTEGER(I4B), ALLOCATABLE :: con(:, :)
  INTEGER(I4B) :: iface, ii
  LOGICAL(LGT) :: isFace(4), isOther

  vert = RefCoord_Pyramid("BIUNIT")
  xij = EquidistancePoint_Pyramid(order=order, xij=vert)
  con = FacetConnectivity_Pyramid(baseInterpol="Lagrange", &
                                  baseContinuity="H1")
  isOther = .TRUE.

  ! base: z = 0
  indx = PACK([(ii, ii=1, SIZE(xij, 2))], ABS(xij(3, :)) .LT. tol)
  node = xij(1:2, indx)
  x = 0.0_DFP
  x(1:2, :) = 2.0_DFP * st - 1.0_DFP
  val = LagrangeEvalAll_Pyramid(order=order, x=x, xij=xij)
  face = LagrangeEvalAll_Quadrangle(order=order, x=x(1:2, :), xij=node)
  CALL OK(SIZE(indx) .EQ. (order + 1)**2 .AND. &
          MAXVAL(ABS(val(:, indx) - face)) .LT. tol, &
          "order "//ToString(order)//": base is a quadrangle")
  val(:, indx) = 0.0_DFP
  isOther = isOther .AND. MAXVAL(ABS(val)) .LT. tol

  ! triangles: x = v0 + s * d1 + t * d2
  ! The monomials of the triangle lose digits at order 6, so the reference
  ! values use its orthogonal basis.
  ! rows 3 to 5 of con are the vertices, column 1 is the base
  DO iface = 1, 4
    v0 = vert(:, con(3, iface + 1))
    d1 = vert(:, con(4, iface + 1)) - v0
    d2 = vert(:, con(5, iface + 1)) - v0
    normal = [d1(2) * d2(3) - d1(3) * d2(2), d1(3) * d2(1) - d1(1) * d2(3), &
              d1(1) * d2(2) - d1(2) * d2(1)]
    indx = PACK([(ii, ii=1, SIZE(xij, 2))], &
             ABS(MATMUL(normal, xij - SPREAD(v0, 2, SIZE(xij, 2)))) .LT. tol)
    node = xij(1:2, indx)
    g = DOT_PRODUCT(d1, d1) * DOT_PRODUCT(d2, d2) - DOT_PRODUCT(d1, d2)**2
    DO ii = 1, SIZE(indx)
      r = [DOT_PRODUCT(d1, xij(:, indx(ii)) - v0), &
           DOT_PRODUCT(d2, xij(:, indx(ii)) - v0)]
      node(1, ii) = (DOT_PRODUCT(d2, d2) * r(1) &
                     - DOT_PRODUCT(d1, d2) * r(2)) / g
      node(2, ii) = (DOT_PRODUCT(d1, d1) * r(2) &
                     - DOT_PRODUCT(d1, d2) * r(1)) / g
    END DO
    DO ii = 1, 3
      x(:, ii) = v0 + st(1, ii) * d1 + st(2, ii) * d2
    END DO
    val = LagrangeEvalAll_Pyramid(order=order, x=x, xij=xij)
    face = LagrangeEvalAll_Triangle(order=order, x=st, xij=node, &
                                    refTriangle="UNIT", &
                                    basisType=Orthogonal)
    isFace(iface) = SIZE(indx) .EQ. (order + 1) * (order + 2) / 2
    IF (isFace(iface)) THEN
      isFace(iface) = MAXVAL(ABS(val(:, indx) - face)) .LT. tol
    END IF
    val(:, indx) = 0.0_DFP
    isOther = isOther .AND. MAXVAL(ABS(val)) .LT. tol
  END DO
  CALL OK(ALL(isFace), "order "//ToString(order)//": sides are triangles")
  CALL OK(isOther, "order "//ToString(order)// &
          ": functions of other points are 0 on a face")
END SUBROUTINE CheckFaces

END PROGRAM main
