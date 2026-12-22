!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Position and order of the equidistant points of a pyramid
!
! The edge and face points are compared with the points of a line, a
! triangle and a quadrangle that have the same vertices.

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE PyramidInterpolationUtility, ONLY: EdgeConnectivity_Pyramid
USE PyramidInterpolationUtility, ONLY: EquidistanceInPoint_Pyramid
USE PyramidInterpolationUtility, ONLY: EquidistancePoint_Pyramid
USE PyramidInterpolationUtility, ONLY: FacetConnectivity_Pyramid
USE PyramidInterpolationUtility, ONLY: LagrangeDOF_Pyramid
USE PyramidInterpolationUtility, ONLY: LagrangeInDOF_Pyramid
USE QuadrangleInterpolationUtility, ONLY: EquidistancePoint_Quadrangle
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: EquidistancePoint_Triangle
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: h = 0.5_DFP
! Biunit pyramid of order 2, Gmsh numbering of Pyramid14
REAL(DFP), PARAMETER :: want2(3, 14) = RESHAPE([REAL(DFP) :: &
                        -1, -1, 0, 1, -1, 0, 1, 1, 0, -1, 1, 0, 0, 0, 1, &
                        0, -1, 0, -1, 0, 0, -h, -h, h, 1, 0, 0, &
                        h, -h, h, 0, 1, 0, h, h, h, -h, h, h, 0, 0, 0], &
                        [3, 14])
! A pyramid whose base is not a parallelogram
REAL(DFP), PARAMETER :: skew(3, 5) = 0.1_DFP * RESHAPE([REAL(DFP) :: &
                        0, 0, 0, 30, 2, 0, 20, 20, 0, -5, 10, 0, &
                        7, 4, 20], [3, 5])
REAL(DFP), ALLOCATABLE :: ans(:, :)
INTEGER(I4B) :: order

! Test 1: order 0 is the centroid
ans = EquidistancePoint_Pyramid(order=0_I4B)
CALL OK(ALL(SHAPE(ans) .EQ. [3, 1]), "order 0: one point")
CALL OK(MAXVAL(ABS(ans(:, 1) - [0.0_DFP, 0.0_DFP, 0.25_DFP])) .LT. tol, &
        "order 0: centroid")

! Test 2: the default is the biunit pyramid
ans = EquidistancePoint_Pyramid(order=2_I4B)
CALL OK(MAXVAL(ABS(ans - want2)) .LT. tol, "order 2: Gmsh Pyramid14")

! Test 3: order 1 to 6 on the biunit and on a skew pyramid
DO order = 1, 6
  CALL CheckInside(order)
  CALL CheckBoundary(order, RefCoord_Pyramid("BIUNIT"), "biunit")
  CALL CheckBoundary(order, skew, "skew")
END DO

CONTAINS

SUBROUTINE CheckInside(order)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the points

  REAL(DFP), ALLOCATABLE :: x(:, :), xin(:, :)
  REAL(DFP) :: gap
  INTEGER(I4B) :: n, nin, ii, jj
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  msg = "order "//ToString(order)//": "
  x = EquidistancePoint_Pyramid(order=order)
  xin = EquidistanceInPoint_Pyramid(order=order)
  n = LagrangeDOF_Pyramid(order=order)
  nin = LagrangeInDOF_Pyramid(order=order)

  gap = HUGE(1.0_DFP)
  DO ii = 1, n
    DO jj = 1, ii - 1
      gap = MIN(gap, NORM2(x(:, ii) - x(:, jj)))
    END DO
  END DO
  CALL OK(gap .GT. 0.1_DFP, msg//"the points are distinct")

  isok = ALL(x(3, :) .GT. -tol)
  isok = isok .AND. ALL(ABS(x(1, :)) .LT. 1.0_DFP - x(3, :) + tol)
  isok = isok .AND. ALL(ABS(x(2, :)) .LT. 1.0_DFP - x(3, :) + tol)
  CALL OK(isok, msg//"the points are in the pyramid")

  isok = ALL(SHAPE(xin) .EQ. [3_I4B, nin])
  IF (isok) isok = ALL(ABS(xin - x(:, n - nin + 1:n)) .LT. tol)
  isok = isok .AND. ALL(xin(3, :) .GT. tol)
  isok = isok .AND. ALL(ABS(xin(1, :)) .LT. 1.0_DFP - xin(3, :) - tol)
  isok = isok .AND. ALL(ABS(xin(2, :)) .LT. 1.0_DFP - xin(3, :) - tol)
  CALL OK(isok, msg//"the last points are inside the cell")
END SUBROUTINE CheckInside

SUBROUTINE CheckBoundary(order, xij, name)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the points
  REAL(DFP), INTENT(IN) :: xij(3, 5)
  !! vertices of the pyramid
  CHARACTER(*), INTENT(IN) :: name
  !! name of the pyramid, for the messages

  REAL(DFP), ALLOCATABLE :: x(:, :), face(:, :)
  REAL(DFP) :: err, s
  INTEGER(I4B) :: edgeCon(2, 8), faceCon(6, 5), cnt, ii, kk, n
  CHARACTER(:), ALLOCATABLE :: msg

  msg = name//", order "//ToString(order)//": "
  x = EquidistancePoint_Pyramid(order=order, xij=xij)
  edgeCon = EdgeConnectivity_Pyramid(baseInterpol="Lagrange", &
                                     baseContinuity="H1")
  faceCon = FacetConnectivity_Pyramid(baseInterpol="Lagrange", &
                                      baseContinuity="H1")

  CALL OK(MAXVAL(ABS(x(:, 1:5) - xij)) .LT. tol, msg//"vertices")

  cnt = 5
  err = 0.0_DFP
  DO ii = 1, 8
    DO kk = 1, order - 1
      cnt = cnt + 1
      s = REAL(kk, DFP) / REAL(order, DFP)
      err = MAX(err, MAXVAL(ABS(x(:, cnt) &
                                - (1.0_DFP - s) * xij(:, edgeCon(1, ii)) &
                                - s * xij(:, edgeCon(2, ii)))))
    END DO
  END DO
  CALL OK(err .LT. tol, msg//"edges")

  err = 0.0_DFP
  DO ii = 1, 5
    n = faceCon(1, ii)
    IF (n .EQ. 4) THEN
      face = EquidistancePoint_Quadrangle(order=order, &
                                          xij=xij(:, faceCon(3:6, ii)))
    ELSE
      face = EquidistancePoint_Triangle(order=order, &
                                        xij=xij(:, faceCon(3:5, ii)))
    END IF
    DO kk = n * order + 1, SIZE(face, 2)
      cnt = cnt + 1
      err = MAX(err, MAXVAL(ABS(x(:, cnt) - face(:, kk))))
    END DO
  END DO
  CALL OK(err .LT. tol, msg//"faces")
  CALL OK(cnt + LagrangeInDOF_Pyramid(order=order) .EQ. SIZE(x, 2), &
          msg//"number of points")
END SUBROUTINE CheckBoundary

END PROGRAM main
