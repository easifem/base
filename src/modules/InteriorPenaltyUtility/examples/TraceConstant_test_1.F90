!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Trace constant of each cell topology

PROGRAM main
USE BaseType, ONLY: elem => TypeElemNameOpt
USE GlobalData, ONLY: DFP
USE InteriorPenaltyUtility, ONLY: TraceConstant
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: order**2 for lines, quadrangles and hexahedra
CALL OK(ABS(TraceConstant(elem%line, 3) - 9.0_DFP) .LT. tol, &
        "line, order 3")
CALL OK(ABS(TraceConstant(elem%quadrangle, 2) - 4.0_DFP) .LT. tol, &
        "quadrangle, order 2")
CALL OK(ABS(TraceConstant(elem%hexahedron, 2) - 4.0_DFP) .LT. tol, &
        "hexahedron, order 2")

! Test 2: p (p + 1) / 2 for triangles
CALL OK(ABS(TraceConstant(elem%triangle, 2) - 3.0_DFP) .LT. tol, &
        "triangle, order 2")

! Test 3: p (p + 2) / 3 for tetrahedra
CALL OK(ABS(TraceConstant(elem%tetrahedron, 3) - 5.0_DFP) .LT. tol, &
        "tetrahedron, order 3")

! Test 4: the constant is 1 for linear simplices
CALL OK(ABS(TraceConstant(elem%triangle, 1) - 1.0_DFP) .LT. tol, &
        "triangle, order 1")
CALL OK(ABS(TraceConstant(elem%tetrahedron, 1) - 1.0_DFP) .LT. tol, &
        "tetrahedron, order 1")

END PROGRAM main
