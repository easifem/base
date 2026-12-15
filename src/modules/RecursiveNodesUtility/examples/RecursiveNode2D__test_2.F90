!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: RecursiveNode2D_ with the EQUILATERAL domain changes only
! ans(1:nrow, 1:ncol)

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: I4B
USE RecursiveNodesUtility, ONLY: RecursiveNode2D
USE RecursiveNodesUtility, ONLY: RecursiveNode2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: order 1 gives 3 nodes; the extra columns of ans stay unchanged
BLOCK
  REAL(DFP) :: ans(2, 5)
  REAL(DFP), ALLOCATABLE :: expected(:, :)
  INTEGER(I4B) :: nrow, ncol

  ans = 1.0_DFP
  CALL RecursiveNode2D_(order=1_I4B, ipType=Equidistance, &
                        domain="EQUILATERAL", ans=ans, nrow=nrow, ncol=ncol)
  expected = RecursiveNode2D(order=1_I4B, ipType=Equidistance, &
                             domain="EQUILATERAL")

  CALL OK(nrow .EQ. 2_I4B .AND. ncol .EQ. 3_I4B, "nrow=2, ncol=3")
  CALL OK(ALL(ABS(ans(:, 1:3) - expected) .LT. tol), "nodes are right")
  CALL OK(ALL(ans(:, 4:5) .EQ. 1.0_DFP), "columns 4 and 5 are unchanged")
END BLOCK

! Test 2: the vertices of order 1 form a triangle of side 2
BLOCK
  REAL(DFP) :: ans(2, 3)
  INTEGER(I4B) :: nrow, ncol

  CALL RecursiveNode2D_(order=1_I4B, ipType=Equidistance, &
                        domain="EQUILATERAL", ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(ABS(NORM2(ans(:, 1) - ans(:, 2)) - 2.0_DFP) .LT. tol .AND. &
          ABS(NORM2(ans(:, 2) - ans(:, 3)) - 2.0_DFP) .LT. tol .AND. &
          ABS(NORM2(ans(:, 3) - ans(:, 1)) - 2.0_DFP) .LT. tol, &
          "all edges have length 2")
END BLOCK

END PROGRAM main
