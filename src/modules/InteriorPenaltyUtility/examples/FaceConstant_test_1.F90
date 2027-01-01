!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Face constant of each cell topology

PROGRAM main
USE BaseType, ONLY: elem => TypeElemNameOpt
USE GlobalData, ONLY: DFP
USE InteriorPenaltyUtility, ONLY: FaceConstant
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL OK(ABS(FaceConstant(elem%line, 1) - 2.0_DFP) .LT. tol, "line")
CALL OK(ABS(FaceConstant(elem%triangle, 1) - 3.0_DFP) .LT. tol, "triangle")
CALL OK(ABS(FaceConstant(elem%quadrangle, 1) - 2.0_DFP) .LT. tol, &
        "quadrangle")
CALL OK(ABS(FaceConstant(elem%tetrahedron, 1) - 4.0_DFP) .LT. tol, &
        "tetrahedron")
CALL OK(ABS(FaceConstant(elem%hexahedron, 1) - 2.0_DFP) .LT. tol, &
        "hexahedron")

END PROGRAM main
