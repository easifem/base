!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: MeshGrid (3D, REAL32) with a different size in each direction

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: REAL32
USE GridPointUtility, ONLY: MeshGrid
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(REAL32), PARAMETER :: a(3) = [1.0_REAL32, 2.0_REAL32, 3.0_REAL32]
REAL(REAL32), PARAMETER :: b(2) = [4.0_REAL32, 5.0_REAL32]
REAL(REAL32), PARAMETER :: c(4) = [6.0_REAL32, 7.0_REAL32, 8.0_REAL32, &
                                   9.0_REAL32]
REAL(REAL32), ALLOCATABLE :: x(:, :, :)
REAL(REAL32), ALLOCATABLE :: y(:, :, :)
REAL(REAL32), ALLOCATABLE :: z(:, :, :)

! Test 1: more points along x than along y
CALL MeshGrid(x, y, z, a, b, c)
CALL CheckGrid(a, b, c, "nx > ny")

! Test 2: fewer points along x than along y, arrays already allocated
CALL MeshGrid(x, y, z, b, a, c)
CALL CheckGrid(b, a, c, "nx < ny")

CONTAINS

SUBROUTINE CheckGrid(xgv, ygv, zgv, label)
  REAL(REAL32), INTENT(IN) :: xgv(:)
  !! grid vector in the x direction
  REAL(REAL32), INTENT(IN) :: ygv(:)
  !! grid vector in the y direction
  REAL(REAL32), INTENT(IN) :: zgv(:)
  !! grid vector in the z direction
  CHARACTER(*), INTENT(IN) :: label
  !! start of the test labels

  INTEGER(I4B) :: ii, jj, kk, s(3)
  LOGICAL(LGT) :: isShape, isOkX, isOkY, isOkZ

  s = [SIZE(xgv), SIZE(ygv), SIZE(zgv)]
  isShape = ALL(SHAPE(x) .EQ. s) .AND. ALL(SHAPE(y) .EQ. s) &
            .AND. ALL(SHAPE(z) .EQ. s)
  CALL OK(isShape, label//": shape of x, y and z is (nx, ny, nz)")

  ! The values are read only if the shape is right
  isOkX = isShape
  isOkY = isShape
  isOkZ = isShape
  IF (isShape) THEN
    DO kk = 1, s(3)
      DO jj = 1, s(2)
        DO ii = 1, s(1)
          isOkX = isOkX .AND. (x(ii, jj, kk) .EQ. xgv(ii))
          isOkY = isOkY .AND. (y(ii, jj, kk) .EQ. ygv(jj))
          isOkZ = isOkZ .AND. (z(ii, jj, kk) .EQ. zgv(kk))
        END DO
      END DO
    END DO
  END IF

  CALL OK(isOkX, label//": x(i,j,k) = xgv(i)")
  CALL OK(isOkY, label//": y(i,j,k) = ygv(j)")
  CALL OK(isOkZ, label//": z(i,j,k) = zgv(k)")
END SUBROUTINE CheckGrid

END PROGRAM main
