!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Penalty parameter on an internal face

PROGRAM main
USE BaseType, ONLY: elem => TypeElemNameOpt
USE BaseType, ONLY: opt => TypeInteriorPenaltyOpt
USE GlobalData, ONLY: DFP
USE InteriorPenaltyUtility, ONLY: PenaltyParamOnInternalFace
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: ans

! The master is a triangle of order 2 with k = 5.
! The slave is a quadrangle of order 1 with k = 3.
! The penalty factor is 2 and the face length is 0.5.

! Test 1: a quarter of the sum of 180 (master) and 12 (slave)
ans = PenaltyParamOnInternalFace( &
      penaltyMethod=opt%elementMeasurePenalty, penaltyFactor=2.0_DFP, &
      masterElemTopo=elem%triangle, slaveElemTopo=elem%quadrangle, &
      masterOrder=2, slaveOrder=1, masterDiffCoeff=5.0_DFP, &
      slaveDiffCoeff=3.0_DFP, faceMeasure=0.5_DFP, &
      masterCellMeasure=0.25_DFP, slaveCellMeasure=0.5_DFP)
CALL OK(ABS(ans - 48.0_DFP) .LT. tol, "elementMeasurePenalty")

! Test 2: the mean of 80 (master) and 12 (slave)
ans = PenaltyParamOnInternalFace( &
      penaltyMethod=opt%meshSizeOrderPenalty, penaltyFactor=2.0_DFP, &
      masterElemTopo=elem%triangle, slaveElemTopo=elem%quadrangle, &
      masterOrder=2, slaveOrder=1, masterDiffCoeff=5.0_DFP, &
      slaveDiffCoeff=3.0_DFP, faceMeasure=0.5_DFP, &
      masterCellMeasure=0.25_DFP, slaveCellMeasure=0.5_DFP)
CALL OK(ABS(ans - 46.0_DFP) .LT. tol, "meshSizeOrderPenalty")

! Test 3: the mean of 4 (master) and 4 (slave)
ans = PenaltyParamOnInternalFace( &
      penaltyMethod=opt%classicalPenalty, penaltyFactor=2.0_DFP, &
      masterElemTopo=elem%triangle, slaveElemTopo=elem%quadrangle, &
      masterOrder=2, slaveOrder=1, masterDiffCoeff=5.0_DFP, &
      slaveDiffCoeff=3.0_DFP, faceMeasure=0.5_DFP, &
      masterCellMeasure=0.25_DFP, slaveCellMeasure=0.5_DFP)
CALL OK(ABS(ans - 4.0_DFP) .LT. tol, "classicalPenalty")

END PROGRAM main
