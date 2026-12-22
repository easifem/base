!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Interpolation points of a pyramid for the types with end points
!
! Test 5 writes error messages to stderr.

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: BlythPozChebyshev
USE GlobalData, ONLY: BlythPozLegendre
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: Fekete
USE GlobalData, ONLY: GaussChebyshevLobatto
USE GlobalData, ONLY: GaussJacobiLobatto
USE GlobalData, ONLY: GaussLegendreLobatto
USE GlobalData, ONLY: GaussUltrasphericalLobatto
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: IsaacChebyshev
USE GlobalData, ONLY: IsaacLegendre
USE PyramidInterpolationUtility, ONLY: EquidistancePoint_Pyramid
USE PyramidInterpolationUtility, ONLY: InterpolationPoint_Pyramid
USE PyramidInterpolationUtility, ONLY: LagrangeEvalAll_Pyramid
USE QuadrangleInterpolationUtility, ONLY: InterpolationPoint_Quadrangle
USE ReferencePyramid_Method, ONLY: GetFaceConnectivity_Pyramid
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: InterpolationPoint_Triangle
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: gll = GaussLegendreLobatto
INTEGER(I4B), PARAMETER :: gcl = GaussChebyshevLobatto
INTEGER(I4B), PARAMETER :: types(8) = [gll, gcl, IsaacLegendre, &
                                       IsaacChebyshev, BlythPozLegendre, &
                                       BlythPozChebyshev, &
                                       GaussUltrasphericalLobatto, &
                                       GaussJacobiLobatto]
INTEGER(I4B), PARAMETER :: lineTypes(8) = [gll, gcl, gll, gcl, gll, gcl, &
                                           GaussUltrasphericalLobatto, &
                                           GaussJacobiLobatto]
!! point type on the edges, for the quadrangle
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: general(3, 5) = 0.5_DFP * RESHAPE([REAL(DFP) :: &
                                         2, 2, 0, 6, 3, 0, 7, 8, 1, &
                                         2, 10, 2, 4, 4, 12], [3, 5])
!! vertices of a general pyramid
INTEGER(I4B) :: ii, order

! Test 1: the points on the faces are those of the triangle and quadrangle
DO ii = 1, SIZE(types)
  CALL CheckFaces(types(ii), lineTypes(ii))
END DO

! Test 2: the points are inside, and do not change if the pyramid is turned
DO ii = 1, SIZE(types)
  CALL CheckSymmetry(types(ii))
END DO

! Test 3: up to order 2 the points are equidistant
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :), want(:, :)
  LOGICAL :: isok
  isok = .TRUE.
  DO order = 0, 2
    x = InterpolationPoint_Pyramid(order=order, ipType=gll, layout="VEFC", &
                                   xij=general)
    want = EquidistancePoint_Pyramid(order=order, xij=general)
    isok = isok .AND. SIZE(x, 2) .EQ. SIZE(want, 2)
    IF (isok) isok = MAXVAL(ABS(x - want)) .LT. tol
  END DO
  CALL OK(isok, "orders 0, 1, 2: equidistant points")
END BLOCK

! Test 4: the largest sum of the absolute Lagrange functions stays small
BLOCK
  REAL(DFP) :: equi, lobatto
  equi = Lebesgue(6_I4B, Equidistance)
  lobatto = Lebesgue(6_I4B, gll)
  CALL OK(equi .GT. 20.0_DFP .AND. lobatto .LT. 10.0_DFP, &
          "order 6, Lebesgue constants: equidistance "//ToString(equi)// &
          ", Lobatto "//ToString(lobatto))
END BLOCK

! Test 5: types without pyramid points print an error
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  x = InterpolationPoint_Pyramid(order=3_I4B, ipType=Fekete, layout="VEFC")
  CALL OK(SIZE(x) .EQ. 0, "Fekete: empty array")
  x = InterpolationPoint_Pyramid(order=3_I4B, ipType=GaussJacobiLobatto, &
                                 layout="VEFC", alpha=1.0_DFP, beta=0.0_DFP)
  CALL OK(SIZE(x) .EQ. 0, "GaussJacobiLobatto, alpha /= beta: empty array")
END BLOCK

CONTAINS

! Points with fixed parameters for the Jacobi and ultraspherical types
FUNCTION GetPoints(order, ipType, xij) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: order, ipType
  !! order and point type
  REAL(DFP), INTENT(IN) :: xij(:, :)
  !! vertices
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! points
  ans = InterpolationPoint_Pyramid(order=order, ipType=ipType, &
                                   layout="VEFC", xij=xij, alpha=1.0_DFP, &
                                   beta=1.0_DFP, lambda=0.7_DFP)
END FUNCTION GetPoints

SUBROUTINE CheckFaces(ipType, lineType)
  INTEGER(I4B), INTENT(IN) :: ipType, lineType
  !! point types of the pyramid and of the quadrangle

  INTEGER(I4B) :: con(49, 5), order, iface, n
  REAL(DFP), ALLOCATABLE :: x(:, :), want(:, :)
  REAL(DFP) :: err

  err = 0.0_DFP
  DO order = 1, 6
    x = GetPoints(order, ipType, general)
    CALL GetFaceConnectivity_Pyramid(con=con, order=order)
    DO iface = 1, 5
      IF (iface .EQ. 1) THEN
        want = InterpolationPoint_Quadrangle( &
               order=order, ipType=lineType, layout="VEFC", &
               xij=general(:, con(1:4, 1)), alpha=1.0_DFP, beta=1.0_DFP, &
               lambda=0.7_DFP)
      ELSE
        want = InterpolationPoint_Triangle( &
               order=order, ipType=ipType, layout="VEFC", &
               xij=general(:, con(1:3, iface)), alpha=1.0_DFP, &
               beta=1.0_DFP, lambda=0.7_DFP)
      END IF
      n = SIZE(want, 2)
      err = MAX(err, MAXVAL(ABS(x(:, con(1:n, iface)) - want)))
    END DO
  END DO
  CALL OK(err .LT. tol, "type "//ToString(ipType)//": faces, error = "// &
          ToString(err))
END SUBROUTINE CheckFaces

SUBROUTINE CheckSymmetry(ipType)
  INTEGER(I4B), INTENT(IN) :: ipType
  !! point type

  INTEGER(I4B) :: order, jj
  REAL(DFP), ALLOCATABLE :: x(:, :)
  REAL(DFP) :: turned(3), mirror(3)
  LOGICAL :: isInside, isSame

  isInside = .TRUE.
  isSame = .TRUE.
  DO order = 1, 6
    x = GetPoints(order, ipType, RefCoord_Pyramid("BIUNIT"))
    isInside = isInside .AND. ALL(x(3, :) .GT. -tol) &
               .AND. ALL(ABS(x(1, :)) .LT. 1.0_DFP - x(3, :) + tol) &
               .AND. ALL(ABS(x(2, :)) .LT. 1.0_DFP - x(3, :) + tol)
    DO jj = 1, SIZE(x, 2)
      turned = [-x(2, jj), x(1, jj), x(3, jj)]
      mirror = [-x(1, jj), x(2, jj), x(3, jj)]
      isSame = isSame .AND. HasPoint(x, turned) .AND. HasPoint(x, mirror)
    END DO
  END DO
  CALL OK(isInside, "type "//ToString(ipType)//": points are inside")
  CALL OK(isSame, "type "//ToString(ipType)//": points are symmetric")
END SUBROUTINE CheckSymmetry

PURE FUNCTION HasPoint(x, y) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:, :)
  !! points
  REAL(DFP), INTENT(IN) :: y(3)
  !! point to find
  LOGICAL :: ans
  !! true if `y` is one of the points
  ans = MINVAL(SUM(ABS(x - SPREAD(y, 2, SIZE(x, 2))), 1)) .LT. tol
END FUNCTION HasPoint

FUNCTION Lebesgue(order, ipType) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: order, ipType
  !! order and point type
  REAL(DFP) :: ans
  !! maximum over the sample points

  INTEGER(I4B), PARAMETER :: n = 16
  REAL(DFP), ALLOCATABLE :: xij(:, :), val(:, :)
  REAL(DFP) :: x(3, (n + 1)**3), a, b, z
  INTEGER(I4B) :: i, j, k, cnt

  cnt = 0
  DO k = 0, n
    z = REAL(k, DFP) / n
    DO j = 0, n
      b = 2.0_DFP * j / n - 1.0_DFP
      DO i = 0, n
        a = 2.0_DFP * i / n - 1.0_DFP
        cnt = cnt + 1
        x(:, cnt) = [(1.0_DFP - z) * a, (1.0_DFP - z) * b, z]
      END DO
    END DO
  END DO

  xij = GetPoints(order, ipType, RefCoord_Pyramid("BIUNIT"))
  val = LagrangeEvalAll_Pyramid(order=order, x=x, xij=xij)
  ans = MAXVAL(SUM(ABS(val), dim=2))
END FUNCTION Lebesgue

END PROGRAM main
