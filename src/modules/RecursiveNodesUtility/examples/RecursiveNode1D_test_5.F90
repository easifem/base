!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: RecursiveNode1D rejects an unsupported ipType.
!
! An unsupported `ipType` (such as `GaussLegendreRadau`), or a Jacobi or
! ultraspherical family without its parameters, gives a 0 by 0 array and
! prints an error message. The 2D and 3D routines do the same.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: GaussJacobiLobatto
USE GlobalData, ONLY: GaussLegendreRadau
USE GlobalData, ONLY: GaussUltrasphericalLobatto
USE GlobalData, ONLY: I4B
USE RecursiveNodesUtility, ONLY: RecursiveNode1D
USE RecursiveNodesUtility, ONLY: RecursiveNode2D
USE RecursiveNodesUtility, ONLY: RecursiveNode3D
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: GaussLegendreRadau is not supported
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = RecursiveNode1D(order=2_I4B, ipType=GaussLegendreRadau)
  CALL OK(ALL(SHAPE(ans) .EQ. [0, 0]), "1D GaussLegendreRadau: 0 by 0")

  ans = RecursiveNode2D(order=2_I4B, ipType=GaussLegendreRadau)
  CALL OK(ALL(SHAPE(ans) .EQ. [0, 0]), "2D GaussLegendreRadau: 0 by 0")

  ans = RecursiveNode3D(order=2_I4B, ipType=GaussLegendreRadau)
  CALL OK(ALL(SHAPE(ans) .EQ. [0, 0]), "3D GaussLegendreRadau: 0 by 0")
END BLOCK

! Test 2: GaussJacobiLobatto without beta gives a 0 by 0 array
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = RecursiveNode1D(order=2_I4B, ipType=GaussJacobiLobatto, &
                        alpha=1.0_DFP)
  CALL OK(ALL(SHAPE(ans) .EQ. [0, 0]), "GaussJacobiLobatto no beta")
END BLOCK

! Test 3: GaussUltrasphericalLobatto without lambda gives 0 by 0
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = RecursiveNode1D(order=2_I4B, ipType=GaussUltrasphericalLobatto)
  CALL OK(ALL(SHAPE(ans) .EQ. [0, 0]), &
          "GaussUltrasphericalLobatto no lambda")
END BLOCK

! Test 4: with alpha and beta, GaussJacobiLobatto gives the nodes
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = RecursiveNode1D(order=2_I4B, ipType=GaussJacobiLobatto, &
                        alpha=1.0_DFP, beta=0.0_DFP)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 3]), "GaussJacobiLobatto: shape")
  CALL OK(ALL(ABS(SUM(ans, DIM=1) - 1.0_DFP) .LT. tol), &
          "GaussJacobiLobatto: columns sum to 1")
END BLOCK

END PROGRAM main
