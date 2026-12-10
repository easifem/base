!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing HeirarchicalBasis_Quadrangle for a flipped face, that is
! a negative faceOrient(3), with cell orders pb /= qb

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadrangleInterpolationUtility, ONLY: HeirarchicalBasis_Quadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The modes 1 to ne are the vertex and edge modes, the rest are cell modes
INTEGER(I4B), PARAMETER :: pb = 3, qb = 4, ne = 2 * pb + 2 * qb
REAL(DFP), ALLOCATABLE :: vp(:, :), vm(:, :)
REAL(DFP) :: xij(2, 2)

xij(:, 1) = [0.2_DFP, -0.4_DFP]
xij(:, 2) = [-0.3_DFP, 0.5_DFP]

vp = Basis([1_I4B, 1_I4B, 1_I4B])
vm = Basis([1_I4B, 1_I4B, -1_I4B])

! Test 1: the flip keeps the vertex and edge modes
BLOCK
  CALL OK(ALL(SHAPE(vm) .EQ. [2, (pb + 1) * (qb + 1)]), "shape")
  CALL OK(MAXVAL(ABS(vm(:, 1:ne) - vp(:, 1:ne))) .LT. tol, &
          "vertex and edge modes do not change")
END BLOCK

! Test 2: the flip keeps the cell modes, but x1 degree runs fastest
BLOCK
  REAL(DFP) :: err
  INTEGER(I4B) :: k1, k2, ii, jj

  err = 0.0_DFP
  DO k1 = 2, pb
    DO k2 = 2, qb
      ii = ne + (qb - 1) * (k1 - 2) + k2 - 1
      jj = ne + (pb - 1) * (k2 - 2) + k1 - 1
      err = MAX(err, MAXVAL(ABS(vm(:, jj) - vp(:, ii))))
    END DO
  END DO
  CALL OK(err .LT. tol, "cell modes are reordered")
END BLOCK

CONTAINS

FUNCTION Basis(faceOrient) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: faceOrient(3)
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = HeirarchicalBasis_Quadrangle( &
        pb=pb, qb=qb, pe3=pb, pe4=pb, qe1=qb, qe2=qb, xij=xij, &
        pe3Orient=1_I4B, pe4Orient=1_I4B, qe1Orient=1_I4B, &
        qe2Orient=1_I4B, faceOrient=faceOrient)
END FUNCTION Basis

END PROGRAM main
