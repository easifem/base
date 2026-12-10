!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing LagrangeCoeff_Tetrahedron_, default reference domain

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Heirarchical
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Orthogonal
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: EquidistancePoint_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: LagrangeCoeff_Tetrahedron_
IMPLICIT NONE

! The caller omits refTetrahedron, so the result must be the same as with
! the default "UNIT".
INTEGER(I4B), PARAMETER :: order = 2, n = 10
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), ALLOCATABLE :: nodes(:, :)
REAL(DFP) :: x(3, 4)

! Nodes of a smaller tetrahedron inside the unit one.
x(:, 1) = [0.1_DFP, 0.1_DFP, 0.1_DFP]
x(:, 2) = [0.6_DFP, 0.1_DFP, 0.1_DFP]
x(:, 3) = [0.1_DFP, 0.6_DFP, 0.1_DFP]
x(:, 4) = [0.1_DFP, 0.1_DFP, 0.6_DFP]
nodes = EquidistancePoint_Tetrahedron(order=order, xij=x)

! Test 1: orthogonal basis
CALL Check(Orthogonal, "orthogonal basis")

! Test 2: hierarchical basis
CALL Check(Heirarchical, "hierarchical basis")

CONTAINS

SUBROUTINE Check(basisType, label)
  INTEGER(I4B), INTENT(IN) :: basisType
  !! basis family
  CHARACTER(*), INTENT(IN) :: label
  !! name of the check

  REAL(DFP) :: c(n, n), c0(n, n)
  INTEGER(I4B) :: nrow, ncol

  c = 0.0_DFP
  c0 = 0.0_DFP

  CALL LagrangeCoeff_Tetrahedron_(order=order, xij=nodes, &
          basisType=basisType, refTetrahedron="UNIT", ans=c0, nrow=nrow, &
          ncol=ncol)

  CALL LagrangeCoeff_Tetrahedron_(order=order, xij=nodes, &
          basisType=basisType, ans=c, nrow=nrow, ncol=ncol)

  CALL OK(nrow .EQ. n .AND. ncol .EQ. n, label//": shape")
  CALL OK(MAXVAL(ABS(c - c0)) .LT. tol .AND. &
          MAXVAL(ABS(c)) .GT. tol, label//": default is UNIT")
END SUBROUTINE Check

END PROGRAM main
