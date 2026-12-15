!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: RecursiveNode2D works for order 100 and above

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: I4B
USE RecursiveNodesUtility, ONLY: RecursiveNode2D
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
INTEGER(I4B), PARAMETER :: order = 100_I4B
INTEGER(I4B), PARAMETER :: nnode = (order + 1) * (order + 2) / 2

! Test 1: barycentric nodes of order 100, each column sums to 1
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = RecursiveNode2D(order=order, ipType=Equidistance)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, nnode]), "order 100: shape")
  CALL OK(ALL(ABS(SUM(ans, DIM=1) - 1.0_DFP) .LT. tol), &
          "order 100: barycentric coordinates sum to 1")
END BLOCK

! Test 2: equidistant nodes of order 100 lie on the lattice of step 1/100
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = RecursiveNode2D(order=order, ipType=Equidistance, domain="UNIT")
  CALL OK(ALL(SHAPE(ans) .EQ. [2, nnode]), "UNIT: shape")
  CALL OK(ALL(ABS(ans * order - ANINT(ans * order)) .LT. tol), &
          "UNIT: nodes are on the lattice")
END BLOCK

END PROGRAM main
