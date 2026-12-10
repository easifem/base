!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: RecursiveNode3D_ with the EQUILATERAL domain changes only
! ans(1:nrow, 1:ncol)

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: I4B
USE RecursiveNodesUtility, ONLY: RecursiveNode3D
USE RecursiveNodesUtility, ONLY: RecursiveNode3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: order 2 gives 10 nodes; the extra columns of ans stay unchanged
BLOCK
  REAL(DFP) :: ans(3, 12)
  REAL(DFP), ALLOCATABLE :: expected(:, :)
  INTEGER(I4B) :: nrow, ncol

  ans = 1.0_DFP
  CALL RecursiveNode3D_(order=2_I4B, ipType=Equidistance, &
                        domain="EQUILATERAL", ans=ans, nrow=nrow, ncol=ncol)
  expected = RecursiveNode3D(order=2_I4B, ipType=Equidistance, &
                             domain="EQUILATERAL")

  CALL OK(nrow .EQ. 3_I4B .AND. ncol .EQ. 10_I4B, "nrow=3, ncol=10")
  CALL OK(ALL(ABS(ans(:, 1:10) - expected) .LT. tol), "nodes are right")
  CALL OK(ALL(ans(:, 11:12) .EQ. 1.0_DFP), &
          "columns 11 and 12 are unchanged")
END BLOCK

END PROGRAM main
