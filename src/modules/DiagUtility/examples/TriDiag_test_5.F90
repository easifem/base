!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: TriDiag with diagNo = 0

PROGRAM main
USE DiagUtility, ONLY: Diag
USE DiagUtility, ONLY: TriDiag
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: the main diagonal keeps d
BLOCK
  REAL(DFP) :: mat(2, 2), d(2)

  d = [1.0_DFP, 2.0_DFP]
  mat = TriDiag(d=d, da=[3.0_DFP, 4.0_DFP], db=[5.0_DFP, 6.0_DFP], &
                diagNo=0_I4B)
  CALL OK(ALL(ABS(mat - Diag(d)) .LT. tol), "full vectors")
END BLOCK

! Test 2: da and db have n - 1 entries
BLOCK
  REAL(DFP) :: mat(3, 3), d(3)

  d = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  mat = TriDiag(d=d, da=[4.0_DFP, 5.0_DFP], db=[6.0_DFP, 7.0_DFP], &
                diagNo=0_I4B)
  CALL OK(ALL(ABS(mat - Diag(d)) .LT. tol), "short vectors")
END BLOCK
END PROGRAM main
