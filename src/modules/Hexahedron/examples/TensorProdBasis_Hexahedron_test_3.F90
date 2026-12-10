!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing TensorProdBasis_Hexahedron at the points of a grid with
! a different number of points in each direction

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: TensorProdBasis_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: x(2) = [-0.5_DFP, 0.5_DFP]
REAL(DFP), PARAMETER :: y(3) = [-0.25_DFP, 0.75_DFP, 0.9_DFP]
REAL(DFP), PARAMETER :: z(4) = [0.1_DFP, 0.3_DFP, -0.6_DFP, -0.8_DFP]
REAL(DFP), ALLOCATABLE :: grid(:, :), list(:, :)
REAL(DFP) :: xij(3, 24)
INTEGER(I4B) :: ii, jj, kk, cnt

! The grid points as a list: x varies fastest, then y, then z
cnt = 0
DO kk = 1, 4
  DO jj = 1, 3
    DO ii = 1, 2
      cnt = cnt + 1
      xij(:, cnt) = [x(ii), y(jj), z(kk)]
    END DO
  END DO
END DO

grid = TensorProdBasis_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B, &
                                  x=x, y=y, z=z, &
                                  basisType1=poly%legendre, &
                                  basisType2=poly%monomial, &
                                  basisType3=poly%monomial)

! Test 1: one row per grid point, one column per basis function
CALL OK(ALL(SHAPE(grid) .EQ. [24, 12]), "grid: shape is (24, 12)")

! Test 2: the same values as for the list of grid points
list = TensorProdBasis_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B, xij=xij, &
                                  basisType1=poly%legendre, &
                                  basisType2=poly%monomial, &
                                  basisType3=poly%monomial)
IF (ALL(SHAPE(grid) .EQ. SHAPE(list))) THEN
  CALL OK(MAXVAL(ABS(grid - list)) .LT. tol, &
          "grid: same values as for the list of points")
ELSE
  CALL OK(.FALSE., "grid: same values as for the list of points")
END IF

END PROGRAM main
