!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Trees for special sets of points
!
! Each tree gives the same nearest distances as a search over all points.

PROGRAM main
USE GlobalData, ONLY: DFP
USE Kdtree2_Module, ONLY: Kdtree2_
USE Kdtree2_Module, ONLY: Kdtree2_create
USE Kdtree2_Module, ONLY: Kdtree2_Destroy
USE Kdtree2_Module, ONLY: Kdtree2_n_nearest
USE Kdtree2_Module, ONLY: Kdtree2_n_nearest_brute_force
USE Kdtree2_Module, ONLY: Kdtree2_r_count
USE Kdtree2_Module, ONLY: Kdtree2Result_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Kdtree2_), POINTER :: tree
REAL(DFP), TARGET :: x(3, 100), one(2, 3)
INTEGER :: ii


! scattered points
CALL SetPoints(x)
tree => Kdtree2_create(x)
CALL Check([0.3_DFP, 0.4_DFP, 0.5_DFP], "scattered points")
CALL Clean()

! search in the first two coordinates only
tree => Kdtree2_create(x, dim=2)
CALL Check([0.3_DFP, 0.4_DFP], "dim = 2")
CALL Clean()
tree => Kdtree2_create(x, dim=2, rearrange=.FALSE.)
CALL Check([0.3_DFP, 0.4_DFP], "dim = 2, no rearranged data")
CALL Clean()

! a node keeps up to 13 points, so more equal points need care
x = 0.25_DFP
tree => Kdtree2_create(x)
CALL Check([0.3_DFP, 0.4_DFP, 0.5_DFP], "100 equal points")
CALL OK(Kdtree2_r_count(tree, x(:, 1), 0.01_DFP) .EQ. 100, &
        "100 equal points: count")
CALL Clean()

! half of the points are equal
CALL SetPoints(x)
x(:, 1:50) = 0.25_DFP
tree => Kdtree2_create(x)
CALL Check([0.3_DFP, 0.4_DFP, 0.5_DFP], "50 equal points")
CALL Clean()

! two values that are next to each other
DO ii = 1, 100
  x(:, ii) = 1.0_DFP
  IF (MOD(ii, 2) .EQ. 0) x(:, ii) = NEAREST(1.0_DFP, 1.0_DFP)
END DO
tree => Kdtree2_create(x)
CALL Check([0.3_DFP, 0.4_DFP, 0.5_DFP], "values next to each other")
CALL Clean()

! points on a line
x = 0.0_DFP
x(2, :) = [(REAL(ii, DFP), ii=1, 100)]
tree => Kdtree2_create(x)
CALL Check([1.0_DFP, 42.2_DFP, 0.0_DFP], "points on a line")
CALL Clean()

! fewer points than a node can keep
one = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
              [2, 3])
tree => Kdtree2_create(one)
CALL Check([0.9_DFP, 0.2_DFP], "three points")

! a tree can be destroyed twice
CALL Kdtree2_Destroy(tree)
CALL Kdtree2_Destroy(tree)
CALL OK(tree%n .EQ. 0 .AND. .NOT. ASSOCIATED(tree%root), "destroyed twice")
DEALLOCATE (tree)

CONTAINS

SUBROUTINE Clean()
  CALL Kdtree2_Destroy(tree)
  DEALLOCATE (tree)
END SUBROUTINE Clean

! Compares the three nearest distances with a search over all points
SUBROUTINE Check(qv, msg)
  REAL(DFP), INTENT(IN) :: qv(:)
  CHARACTER(*), INTENT(IN) :: msg
  TYPE(Kdtree2Result_) :: res(3), exact(3)

  CALL Kdtree2_n_nearest(tree, qv, 3, res)
  CALL Kdtree2_n_nearest_brute_force(tree, qv, 3, exact)
  CALL OK(ABS(MAXVAL(res%dis) - exact(3)%dis) .LT. tol .AND. &
          ABS(MINVAL(res%dis) - exact(1)%dis) .LT. tol, msg)
END SUBROUTINE Check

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
