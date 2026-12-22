!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Points in a ball, compared with a search over all points
!
! The argument r2 is the square of the radius.

PROGRAM main
USE GlobalData, ONLY: DFP
USE Kdtree2_Module, ONLY: Kdtree2_
USE Kdtree2_Module, ONLY: Kdtree2_create
USE Kdtree2_Module, ONLY: Kdtree2_Destroy
USE Kdtree2_Module, ONLY: Kdtree2_r_count
USE Kdtree2_Module, ONLY: Kdtree2_r_count_around_point
USE Kdtree2_Module, ONLY: Kdtree2_r_nearest
USE Kdtree2_Module, ONLY: Kdtree2_r_nearest_around_point
USE Kdtree2_Module, ONLY: Kdtree2_r_nearest_brute_force
USE Kdtree2_Module, ONLY: Kdtree2Result_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER, PARAMETER :: n = 2000, tquery = 50
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP, r2 = 0.04_DFP
TYPE(Kdtree2_), POINTER :: tree
TYPE(Kdtree2Result_) :: res(n), exact(n)
REAL(DFP), TARGET :: x(3, n), q(3, tquery), grid(2, 25)
INTEGER :: ii, jj, nfound, nexact
LOGICAL :: isok, isCount


CALL SetPoints(x)
CALL SetPoints(q)
q = 1.4_DFP * q - 0.17_DFP

tree => Kdtree2_create(x, sort=.TRUE.)
isok = .TRUE.
isCount = .TRUE.
DO ii = 1, tquery
  CALL Kdtree2_r_nearest(tree, q(:, ii), r2, nfound, n, res)
  CALL Kdtree2_r_nearest_brute_force(tree, q(:, ii), r2, nexact, exact)
  isok = isok .AND. nfound .EQ. nexact
  IF (isok) isok = ALL(res(1:nfound)%idx .EQ. exact(1:nfound)%idx) .AND. &
                   ALL(ABS(res(1:nfound)%dis - exact(1:nfound)%dis) &
                       .LT. tol)
  isCount = isCount .AND. &
            Kdtree2_r_count(tree, q(:, ii), r2) .EQ. nexact
END DO
CALL OK(isok, "r_nearest: same points and distances")
CALL OK(isCount, "r_count: same number")

! around point 9: correltime = 1 leaves out the point itself
CALL Kdtree2_r_nearest_brute_force(tree, x(:, 9), r2, nexact, exact)
CALL Kdtree2_r_nearest_around_point(tree, 9, 0, r2, nfound, n, res)
CALL OK(nfound .EQ. nexact .AND. &
        ALL(res(1:nfound)%idx .EQ. exact(1:nfound)%idx), &
        "r_nearest_around_point, correltime = 0")
CALL Kdtree2_r_nearest_around_point(tree, 9, 1, r2, nfound, n, res)
CALL OK(nfound .EQ. nexact - 1 .AND. &
        ALL(res(1:nfound)%idx .EQ. exact(2:nexact)%idx), &
        "r_nearest_around_point, correltime = 1")
CALL OK(Kdtree2_r_count_around_point(tree, 9, 0, r2) .EQ. nexact .AND. &
        Kdtree2_r_count_around_point(tree, 9, 1, r2) .EQ. nexact - 1, &
        "r_count_around_point")

! too little storage: nfound is the full number, the rest is not touched
res%idx = -7
CALL Kdtree2_r_nearest(tree, x(:, 9), r2, nfound, 5, res)
CALL OK(nfound .EQ. nexact .AND. nfound .GT. 5, "small nalloc: nfound")
CALL OK(ALL(res(1:5)%idx .GT. 0) .AND. ALL(res(6:)%idx .EQ. -7), &
        "small nalloc: writes only nalloc results")
CALL OK(ALL(res(1:4)%dis .LE. res(2:5)%dis), "small nalloc: sorted")
res%idx = -7
CALL Kdtree2_r_nearest_around_point(tree, 9, 0, r2, nfound, 5, res)
CALL OK(nfound .EQ. nexact .AND. ALL(res(6:)%idx .EQ. -7), &
        "around a point, small nalloc")

! no point in the ball
CALL Kdtree2_r_nearest(tree, [9.0_DFP, 9.0_DFP, 9.0_DFP], r2, nfound, n, res)
CALL OK(nfound .EQ. 0, "empty ball")
CALL Kdtree2_Destroy(tree)
DEALLOCATE (tree)

! grid: the points at the distance r are in the ball
DO jj = 1, 5
  DO ii = 1, 5
    grid(:, ii + 5 * (jj - 1)) = REAL([ii, jj], DFP)
  END DO
END DO
tree => Kdtree2_create(grid)
CALL OK(Kdtree2_r_count(tree, [3.0_DFP, 3.0_DFP], 1.0_DFP) .EQ. 5, &
        "grid: points on the sphere are counted")
CALL Kdtree2_r_nearest_brute_force(tree, [3.0_DFP, 3.0_DFP], 1.0_DFP, &
                                   nexact, exact)
CALL OK(nexact .EQ. 5, "grid: brute force also counts them")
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
