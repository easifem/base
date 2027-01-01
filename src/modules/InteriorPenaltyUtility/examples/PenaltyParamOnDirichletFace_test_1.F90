!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Penalty parameter on a Dirichlet face

PROGRAM main
USE BaseType, ONLY: elem => TypeElemNameOpt
USE BaseType, ONLY: opt => TypeInteriorPenaltyOpt
USE GlobalData, ONLY: DFP
USE InteriorPenaltyUtility, ONLY: PenaltyParamOnDirichletFace
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: ans

! The penalty factor is 2 and the diffusion coefficient is 5.

! Test 1: factor * 3 faces * trace constant 3 * k * 0.5 / 0.25
ans = PenaltyParamOnDirichletFace( &
      penaltyMethod=opt%elementMeasurePenalty, penaltyFactor=2.0_DFP, &
      elemTopo=elem%triangle, order=2, diffCoeff=5.0_DFP, &
      faceMeasure=0.5_DFP, cellMeasure=0.25_DFP)
CALL OK(ABS(ans - 180.0_DFP) .LT. tol, "elementMeasurePenalty: triangle")

! Test 2: factor * k * order**2 / h, h is the face length in 2D
ans = PenaltyParamOnDirichletFace( &
      penaltyMethod=opt%meshSizeOrderPenalty, penaltyFactor=2.0_DFP, &
      elemTopo=elem%quadrangle, order=2, diffCoeff=5.0_DFP, &
      faceMeasure=0.5_DFP, cellMeasure=0.25_DFP)
CALL OK(ABS(ans - 80.0_DFP) .LT. tol, "meshSizeOrderPenalty: quadrangle")

! Test 3: h is the cell length in 1D
ans = PenaltyParamOnDirichletFace( &
      penaltyMethod=opt%meshSizeOrderPenalty, penaltyFactor=2.0_DFP, &
      elemTopo=elem%line, order=1, diffCoeff=5.0_DFP, &
      faceMeasure=1.0_DFP, cellMeasure=0.25_DFP)
CALL OK(ABS(ans - 40.0_DFP) .LT. tol, "meshSizeOrderPenalty: line")

! Test 4: factor / h, h is the square root of the face area in 3D
ans = PenaltyParamOnDirichletFace( &
      penaltyMethod=opt%classicalPenalty, penaltyFactor=2.0_DFP, &
      elemTopo=elem%hexahedron, order=2, diffCoeff=5.0_DFP, &
      faceMeasure=0.25_DFP, cellMeasure=0.125_DFP)
CALL OK(ABS(ans - 4.0_DFP) .LT. tol, "classicalPenalty: hexahedron")

END PROGRAM main
