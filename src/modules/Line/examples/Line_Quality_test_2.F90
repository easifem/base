!> author: Vikas Sharma, Ph.D.
! date: 2026-12-07
! summary: Line_Quality is 1 for a real segment and 0 for a degenerate one.

PROGRAM main
USE BaseType, ONLY: ReferenceLine_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceLine_Method, ONLY: Line_Quality
USE ReferenceLine_Method, ONLY: ReferenceLine
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(ReferenceLine_) :: ref

ref = ReferenceLine(nsd=3_I4B)

! Test 1: a segment in 3D has quality 1
BLOCK
  REAL(DFP) :: xij(3, 2)
  xij(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  xij(:, 2) = [4.0_DFP, 6.0_DFP, 3.0_DFP]
  CALL OK(Line_Quality(refelem=ref, xij=xij, measure=1_I4B) == 1.0_DFP, &
          "segment of positive length has quality 1")
END BLOCK

! Test 2: a degenerate segment has quality 0
BLOCK
  REAL(DFP) :: xij(3, 2)
  xij(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  xij(:, 2) = xij(:, 1)
  CALL OK(Line_Quality(refelem=ref, xij=xij, measure=1_I4B) == 0.0_DFP, &
          "degenerate segment has quality 0")
END BLOCK

! Test 3: a short segment in 2D has quality 1
BLOCK
  REAL(DFP) :: xij(2, 2)
  xij(:, 1) = [0.0_DFP, 0.0_DFP]
  xij(:, 2) = [1.0E-3_DFP, 0.0_DFP]
  CALL OK(Line_Quality(refelem=ref, xij=xij, measure=2_I4B) == 1.0_DFP, &
          "short segment has quality 1")
END BLOCK

END PROGRAM main
