!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: SetTriDiag on rectangular matrices

PROGRAM main
USE DiagUtility, ONLY: SetTriDiag
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: more columns than rows
BLOCK
  REAL(DFP) :: mat(2, 4), want(2, 4)

  mat = 0.0_DFP
  CALL SetTriDiag(mat, d=[1.0_DFP, 2.0_DFP], da=[3.0_DFP, 4.0_DFP], &
                  db=[5.0_DFP])

  want(1, :) = [1.0_DFP, 3.0_DFP, 0.0_DFP, 0.0_DFP]
  want(2, :) = [5.0_DFP, 2.0_DFP, 4.0_DFP, 0.0_DFP]
  CALL OK(ALL(ABS(mat - want) .LT. tol), "2 x 4")
END BLOCK

! Test 2: more rows than columns
BLOCK
  REAL(DFP) :: mat(4, 2), want(4, 2)

  mat = 0.0_DFP
  CALL SetTriDiag(mat, d=[1.0_DFP, 2.0_DFP], da=[3.0_DFP], &
                  db=[4.0_DFP, 5.0_DFP])

  want(1, :) = [1.0_DFP, 3.0_DFP]
  want(2, :) = [4.0_DFP, 2.0_DFP]
  want(3, :) = [0.0_DFP, 5.0_DFP]
  want(4, :) = [0.0_DFP, 0.0_DFP]
  CALL OK(ALL(ABS(mat - want) .LT. tol), "4 x 2")
END BLOCK

! Test 3: vectors of size 1
BLOCK
  REAL(DFP) :: mat(4, 2), want(4, 2)

  mat = 0.0_DFP
  CALL SetTriDiag(mat, d=[1.0_DFP], da=[2.0_DFP], db=[3.0_DFP])

  want(1, :) = [1.0_DFP, 2.0_DFP]
  want(2, :) = [3.0_DFP, 1.0_DFP]
  want(3, :) = [0.0_DFP, 3.0_DFP]
  want(4, :) = [0.0_DFP, 0.0_DFP]
  CALL OK(ALL(ABS(mat - want) .LT. tol), "4 x 2, vectors of size 1")
END BLOCK
END PROGRAM main
