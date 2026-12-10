!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing OrthogonalBasis_Tetrahedron on grids of any size

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MappingUtility, ONLY: FromBiUnitHexahedron2BiUnitTetrahedron
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: OrthogonalBasis_Tetrahedron
IMPLICIT NONE

! The grid form takes collapsed coordinates. The point form takes the
! Cartesian coordinates of the same points. Both must give the same values.
REAL(DFP), PARAMETER :: a(3) = [-0.5_DFP, 0.1_DFP, 0.6_DFP]
REAL(DFP), PARAMETER :: b(2) = [0.2_DFP, -0.4_DFP]
REAL(DFP), PARAMETER :: c(4) = [-0.7_DFP, -0.2_DFP, 0.3_DFP, 0.8_DFP]

! Test 1: grid of 3 * 2 * 4 = 24 points
CALL OK(IsSame(a, b, c, 3_I4B), "24 points, order 3")

! Test 2: grid of one point
CALL OK(IsSame(a(1:1), b(1:1), c(1:1), 2_I4B), "1 point, order 2")

! Test 3: order 0
CALL OK(IsSame(a, b, c, 0_I4B), "24 points, order 0")

CONTAINS

FUNCTION IsSame(x, y, z, order) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:), y(:), z(:)
  INTEGER(I4B), INTENT(IN) :: order
  LOGICAL :: ans
  REAL(DFP), ALLOCATABLE :: cube(:, :), tet(:, :), v1(:, :), v2(:, :)
  INTEGER(I4B) :: ii, jj, kk, cnt

  ALLOCATE (cube(3, SIZE(x) * SIZE(y) * SIZE(z)))

  ! z changes fastest, then y, then x
  cnt = 0
  DO ii = 1, SIZE(x)
    DO jj = 1, SIZE(y)
      DO kk = 1, SIZE(z)
        cnt = cnt + 1
        cube(:, cnt) = [x(ii), y(jj), z(kk)]
      END DO
    END DO
  END DO

  tet = FromBiUnitHexahedron2BiUnitTetrahedron(cube)

  v1 = OrthogonalBasis_Tetrahedron(order=order, x=x, y=y, z=z, &
                                   refTetrahedron="BIUNIT")
  v2 = OrthogonalBasis_Tetrahedron(order=order, xij=tet, &
                                   refTetrahedron="BIUNIT")

  ans = MAXVAL(ABS(v1 - v2)) .LT. 1.0E-10_DFP
END FUNCTION IsSame

END PROGRAM main
