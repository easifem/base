!> author: Vikas Sharma, Ph. D.
! date: 2026-12-25
! summary: Testing the Get methods of points and weights of a reused object
!
! Description:
!   The same object gets more points, and then fewer points, in 1D, 2D and
!   3D. Old values stay in `obj%points` outside the data. The methods must
!   return the data only. The arrays of the caller are also used again.

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: GetQuadraturePoints
USE QuadraturePoint_Method, ONLY: GetQuadraturePoints_
USE QuadraturePoint_Method, ONLY: GetQuadratureWeights_
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: unused = 99.0_DFP
TYPE(QuadraturePoint_) :: obj
REAL(DFP), ALLOCATABLE :: points(:, :), weights(:)
INTEGER(I4B) :: txi

DO txi = 3, 1, -1
  CALL Check(txi, 2_I4B)
  CALL Check(txi, 6_I4B)
  CALL Check(txi, 3_I4B)
END DO

CONTAINS

!> Checks all methods for `n` points with `txi` coordinates
SUBROUTINE Check(txi, n)
  INTEGER(I4B), INTENT(IN) :: txi, n
  REAL(DFP) :: pts(txi + 1, n), exact(3, n), large(4, n + 2), w(n + 2)
  REAL(DFP) :: x(3), wt
  INTEGER(I4B) :: ii, jj, nrow, ncol, tsize
  LOGICAL :: isok

  ! coordinates and weights, all entries are different
  DO CONCURRENT(ii=1:txi + 1, jj=1:n)
    pts(ii, jj) = REAL(100 * txi + 10 * jj + ii, DFP)
  END DO
  exact = 0.0_DFP
  exact(1:txi, :) = pts(1:txi, :)
  CALL Initiate(obj=obj, points=pts)

  ! Test 1: one point
  isok = .TRUE.
  DO jj = 1, n
    x = unused
    CALL GetQuadraturePoints(obj=obj, points=x, weights=wt, num=jj)
    isok = isok .AND. ALL(x .EQ. exact(:, jj)) .AND. wt .EQ. pts(txi + 1, jj)
  END DO
  CALL OK(isok, "GetQuadraturePoints1")

  ! Test 2: all points
  CALL GetQuadraturePoints(obj=obj, points=points, weights=weights)
  isok = ALL(SHAPE(points) .EQ. [3, n]) .AND. SIZE(weights) .EQ. n
  CALL OK(isok, "GetQuadraturePoints2: size")
  IF (isok) THEN
    isok = ALL(points .EQ. exact) .AND. ALL(weights .EQ. pts(txi + 1, :))
  END IF
  CALL OK(isok, "GetQuadraturePoints2: values")

  ! Test 3: arrays that are larger than needed
  large = unused
  w = unused
  CALL GetQuadraturePoints_(obj=obj, points=large, weights=w, nrow=nrow, &
                            ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. n, "GetQuadraturePoints_1: size")
  CALL OK(ALL(large(1:3, 1:n) .EQ. exact) .AND. &
          ALL(w(1:n) .EQ. pts(txi + 1, :)), "GetQuadraturePoints_1: values")
  CALL OK(ALL(large(4, :) .EQ. unused) .AND. &
          ALL(large(:, n + 1:) .EQ. unused) .AND. &
          ALL(w(n + 1:) .EQ. unused), "GetQuadraturePoints_1: the rest")

  ! Test 4: weights only
  w = unused
  CALL GetQuadratureWeights_(obj=obj, weights=w, tsize=tsize)
  CALL OK(tsize .EQ. n .AND. ALL(w(1:n) .EQ. pts(txi + 1, :)) .AND. &
          ALL(w(n + 1:) .EQ. unused), "GetQuadratureWeights1_")
END SUBROUTINE Check

END PROGRAM main
