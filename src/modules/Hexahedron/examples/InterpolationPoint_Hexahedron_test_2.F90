!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing InterpolationPoint_Hexahedron with the INCREASING
! layout, where x is the slowest and z the fastest index

PROGRAM main
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: InterpolationPoint_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: the same order in every direction
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  REAL(DFP) :: expected(3, 27)

  expected = Grid(p=2_I4B, q=2_I4B, r=2_I4B)
  x = InterpolationPoint_Hexahedron(order=2_I4B, &
                                    ipType=ipopt%Equidistance, &
                                    layout="INCREASING")
  CALL OK(ALL(SHAPE(x) .EQ. [3, 27]), "order 2: shape is (3, 27)")
  CALL OK(MAXVAL(ABS(x - expected)) .LT. tol, "order 2: all points")
END BLOCK

! Test 2: the x order is larger than the y and z orders
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  REAL(DFP) :: expected(3, 24)

  expected = Grid(p=3_I4B, q=2_I4B, r=1_I4B)
  x = InterpolationPoint_Hexahedron(p=3_I4B, q=2_I4B, r=1_I4B, &
                                    ipType1=ipopt%Equidistance, &
                                    ipType2=ipopt%Equidistance, &
                                    ipType3=ipopt%Equidistance, &
                                    layout="INCREASING")
  CALL OK(ALL(SHAPE(x) .EQ. [3, 24]), "p=3,q=2,r=1: shape is (3, 24)")
  CALL OK(MAXVAL(ABS(x - expected)) .LT. tol, "p=3,q=2,r=1: all points")
END BLOCK

CONTAINS

! Equally spaced grid on [-1, 1]^3 in INCREASING order
PURE FUNCTION Grid(p, q, r) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: p
  !! order in x direction
  INTEGER(I4B), INTENT(IN) :: q
  !! order in y direction
  INTEGER(I4B), INTENT(IN) :: r
  !! order in z direction
  REAL(DFP) :: ans(3, (p + 1) * (q + 1) * (r + 1))
  !! points, one per column

  INTEGER(I4B) :: ii, jj, kk, cnt

  cnt = 0
  DO ii = 0, p
    DO jj = 0, q
      DO kk = 0, r
        cnt = cnt + 1
        ans(1, cnt) = -1.0_DFP + 2.0_DFP * REAL(ii, DFP) / REAL(p, DFP)
        ans(2, cnt) = -1.0_DFP + 2.0_DFP * REAL(jj, DFP) / REAL(q, DFP)
        ans(3, cnt) = -1.0_DFP + 2.0_DFP * REAL(kk, DFP) / REAL(r, DFP)
      END DO
    END DO
  END DO
END FUNCTION Grid

END PROGRAM main
