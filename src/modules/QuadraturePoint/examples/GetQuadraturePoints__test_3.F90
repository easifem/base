!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Testing GetQuadraturePoints_ without weights

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: GetQuadraturePoints_
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: unused = 99.0_DFP

TYPE(QuadraturePoint_) :: obj
INTEGER(I4B) :: txi

! Points in 1D, 2D and 3D. The object is used again, first with more points,
! and then with fewer points.
DO txi = 1, 3
  CALL Check(txi, 2_I4B)
  CALL Check(txi, 4_I4B)
  CALL Check(txi, 1_I4B)
END DO

CONTAINS

SUBROUTINE Check(txi, n)
  INTEGER(I4B), INTENT(IN) :: txi, n
  REAL(DFP) :: pts(txi + 1, n), large(txi + 2, n + 3), exact(txi, n)
  INTEGER(I4B) :: ii, jj, nrow, ncol

  ! coordinates and weights, all entries are different
  DO CONCURRENT(ii=1:txi + 1, jj=1:n)
    pts(ii, jj) = REAL(10 * jj + ii, DFP)
  END DO
  CALL Initiate(obj=obj, points=pts)

  ! Test 1: an array that is larger than needed
  large = unused
  CALL GetQuadraturePoints_(obj=obj, points=large, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. txi, "nrow")
  CALL OK(ncol .EQ. n, "ncol")
  CALL OK(ALL(large(1:txi, 1:n) .EQ. pts(1:txi, :)), "coordinates")
  CALL OK(ALL(large(txi + 1:, :) .EQ. unused), "other rows")
  CALL OK(ALL(large(:, n + 1:) .EQ. unused), "other columns")

  ! Test 2: an array of the exact size
  exact = unused
  CALL GetQuadraturePoints_(obj, exact, nrow, ncol)
  CALL OK(ALL(exact .EQ. pts(1:txi, :)), "array of the exact size")
END SUBROUTINE Check

END PROGRAM main
