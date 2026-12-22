!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Nearest points, compared with a search over all points
!
! The queries are inside and outside the box of the points.

PROGRAM main
USE GlobalData, ONLY: DFP
USE Kdtree2_Module, ONLY: Kdtree2_
USE Kdtree2_Module, ONLY: Kdtree2_create
USE Kdtree2_Module, ONLY: Kdtree2_Destroy
USE Kdtree2_Module, ONLY: Kdtree2_n_nearest
USE Kdtree2_Module, ONLY: Kdtree2_n_nearest_around_point
USE Kdtree2_Module, ONLY: Kdtree2_n_nearest_brute_force
USE Kdtree2_Module, ONLY: Kdtree2Result_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER, PARAMETER :: n = 2000, nn = 15, tquery = 50
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Kdtree2_), POINTER :: tree
TYPE(Kdtree2Result_) :: res(nn), exact(nn), many(8)
REAL(DFP), TARGET :: x(3, n), q(3, tquery), few(2, 5)
INTEGER :: ii, jj
LOGICAL :: isok, issame


CALL SetPoints(x)
CALL SetPoints(q)
q = 1.6_DFP * q - 0.27_DFP

! sorted results, with and without the rearranged copy of the data
DO jj = 1, 2
  tree => Kdtree2_create(x, sort=.TRUE., rearrange=jj .EQ. 1)
  isok = .TRUE.
  DO ii = 1, tquery
    CALL Kdtree2_n_nearest(tree, q(:, ii), nn, res)
    CALL Kdtree2_n_nearest_brute_force(tree, q(:, ii), nn, exact)
    isok = isok .AND. ALL(res%idx .EQ. exact%idx) &
           .AND. ALL(ABS(res%dis - exact%dis) .LT. tol)
  END DO
  IF (jj .EQ. 1) CALL OK(isok, "sorted, rearranged data")
  IF (jj .EQ. 2) CALL OK(isok, "sorted, original data")

  ! around a point of the tree: correltime = 0 keeps the point itself, 1
  ! leaves it out
  isok = .TRUE.
  issame = .TRUE.
  DO ii = 1, n, 100
    CALL Kdtree2_n_nearest_brute_force(tree, x(:, ii), nn, exact)
    CALL Kdtree2_n_nearest_around_point(tree, ii, 0, nn, res)
    issame = issame .AND. ALL(res%idx .EQ. exact%idx)
    CALL Kdtree2_n_nearest_around_point(tree, ii, 1, nn - 1, res)
    isok = isok .AND. ALL(res(1:nn - 1)%idx .EQ. exact(2:nn)%idx)
  END DO
  CALL OK(issame, "around a point, correltime = 0")
  CALL OK(isok, "around a point, correltime = 1")
  CALL Kdtree2_Destroy(tree)
  DEALLOCATE (tree)
END DO

! around a point, with fewer coordinates than the data
tree => Kdtree2_create(x, dim=2, sort=.TRUE.)
CALL Kdtree2_n_nearest_around_point(tree, 7, 0, nn, res)
CALL Kdtree2_n_nearest_brute_force(tree, x(1:2, 7), nn, exact)
CALL OK(ALL(res%idx .EQ. exact%idx), "around a point, dim = 2")
CALL Kdtree2_Destroy(tree)
DEALLOCATE (tree)

! results that are not sorted
tree => Kdtree2_create(x)
CALL Kdtree2_n_nearest(tree, q(:, 1), nn, res)
CALL Kdtree2_n_nearest_brute_force(tree, q(:, 1), nn, exact)
isok = .TRUE.
DO ii = 1, nn
  isok = isok .AND. ANY(res%idx .EQ. exact(ii)%idx)
END DO
CALL OK(isok, "not sorted: same points")
CALL Kdtree2_Destroy(tree)
DEALLOCATE (tree)

! more results than points
few = x(1:2, 1:5)
tree => Kdtree2_create(few, sort=.TRUE.)
many%idx = 999
many%dis = -1.0_DFP
CALL Kdtree2_n_nearest(tree, q(1:2, 1), 8, many)
CALL Kdtree2_n_nearest_brute_force(tree, q(1:2, 1), 5, exact)
CALL OK(ALL(many(1:5)%idx .EQ. exact(1:5)%idx), "nn > n: all points, sorted")
CALL OK(ALL(many(6:8)%idx .EQ. -1), "nn > n: idx = -1 for the rest")
CALL Kdtree2_Destroy(tree)
DEALLOCATE (tree)

CONTAINS

! Scattered points in the unit box. The same points come in each run.
SUBROUTINE SetPoints(x)
  REAL(DFP), INTENT(OUT) :: x(:, :)
  REAL(DFP), PARAMETER :: step(3) = [0.8191725134_DFP, 0.6710436067_DFP, &
                                     0.5497004779_DFP]
  INTEGER :: ii

  DO ii = 1, SIZE(x, 2)
    x(:, ii) = MOD(REAL(ii, DFP)**2 * step(1:SIZE(x, 1)), 1.0_DFP)
  END DO
END SUBROUTINE SetPoints

END PROGRAM main
