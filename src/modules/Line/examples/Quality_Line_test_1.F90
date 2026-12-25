!> author: Vikas Sharma, Ph.D.
! date: 2026-11-20
! summary: Quality_Line returns 1 for a segment of positive length.

PROGRAM main
USE BaseType, ONLY: ReferenceLine_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceLine_Method, ONLY: Quality_Line
USE ReferenceLine_Method, ONLY: ReferenceLine
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(ReferenceLine_) :: ref
REAL(DFP) :: xij(1, 2)

ref = ReferenceLine(nsd=1_I4B)
xij(1, :) = [0.0_DFP, 3.0_DFP]

! Test 1: measure 1
BLOCK
  CALL OK(Quality_Line(refelem=ref, xij=xij, measure=1_I4B) == 1.0_DFP, &
          "measure 1 returns one")
END BLOCK

! Test 2: measure 2
BLOCK
  CALL OK(Quality_Line(refelem=ref, xij=xij, measure=2_I4B) == 1.0_DFP, &
          "measure 2 returns one")
END BLOCK

END PROGRAM main
