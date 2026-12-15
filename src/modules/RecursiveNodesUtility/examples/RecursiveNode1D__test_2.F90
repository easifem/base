!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: RecursiveNode1D_ reads domain names without regard to case.
!
! An unknown domain name sets nrow and ncol to 0, leaves ans unchanged
! and prints an error message.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: I4B
USE RecursiveNodesUtility, ONLY: RecursiveNode1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: mixed case "bA" fills two barycentric rows
BLOCK
  REAL(DFP) :: ans(2, 3)
  INTEGER(I4B) :: nrow, ncol

  ans = -9.0_DFP
  CALL RecursiveNode1D_(order=2_I4B, ipType=Equidistance, domain="bA", &
                        ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 3, "bA: sizes")
  CALL OK(ALL(ABS(ans(1, :) - [0.0_DFP, 0.5_DFP, 1.0_DFP]) .LT. tol), &
          "bA: row 1")
  CALL OK(ALL(ABS(ans(2, :) - [1.0_DFP, 0.5_DFP, 0.0_DFP]) .LT. tol), &
          "bA: row 2")
END BLOCK

! Test 2: mixed case "Bi" gives biunit nodes
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol

  CALL RecursiveNode1D_(order=1_I4B, ipType=Equidistance, domain="bI", &
                        ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 1 .AND. ncol .EQ. 2, "bI: sizes")
  CALL OK(ALL(ABS(ans(1, 1:2) - [-1.0_DFP, 1.0_DFP]) .LT. tol), &
          "bI: values")
END BLOCK

! Test 3: an unknown name writes nothing
BLOCK
  REAL(DFP) :: ans(2, 3)
  INTEGER(I4B) :: nrow, ncol

  ans = -9.0_DFP
  CALL RecursiveNode1D_(order=2_I4B, ipType=Equidistance, domain="XY", &
                        ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "XY: sizes are 0")
  CALL OK(ALL(ans .EQ. -9.0_DFP), "XY: ans unchanged")
END BLOCK
END PROGRAM main
