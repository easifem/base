!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: JacobianHexahedron when the vertices have opposite orientation

PROGRAM main
USE GlobalData, ONLY: DFP
USE MappingUtility, ONLY: JacobianHexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xcw(3, 8)

! the box [0,2] x [0,3] x [0,4], with the top face first
xcw(:, 1) = [0.0_DFP, 0.0_DFP, 4.0_DFP]
xcw(:, 2) = [2.0_DFP, 0.0_DFP, 4.0_DFP]
xcw(:, 3) = [2.0_DFP, 3.0_DFP, 4.0_DFP]
xcw(:, 4) = [0.0_DFP, 3.0_DFP, 4.0_DFP]
xcw(1:2, 5:8) = xcw(1:2, 1:4)
xcw(3, 5:8) = 0.0_DFP

CALL OK(ABS(JacobianHexahedron("UNIT", "HEXAHEDRON", xcw) - 24.0_DFP) &
        .LT. tol, "UNIT to HEXAHEDRON")
CALL OK(ABS(JacobianHexahedron("BIUNIT", "HEXAHEDRON", xcw) - 3.0_DFP) &
        .LT. tol, "BIUNIT to HEXAHEDRON")
CALL OK(ABS(JacobianHexahedron("HEXAHEDRON", "UNIT", xcw) - &
            1.0_DFP / 24.0_DFP) .LT. tol, "HEXAHEDRON to UNIT")
CALL OK(ABS(JacobianHexahedron("HEXAHEDRON", "BIUNIT", xcw) - &
            1.0_DFP / 3.0_DFP) .LT. tol, "HEXAHEDRON to BIUNIT")
END PROGRAM main
