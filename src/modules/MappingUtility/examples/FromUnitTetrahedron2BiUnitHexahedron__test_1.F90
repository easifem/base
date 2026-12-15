!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: FromUnitTetrahedron2BiUnitHexahedron_ without allocation

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MappingUtility, ONLY: FromUnitTetrahedron2BiUnitHexahedron
USE MappingUtility, ONLY: FromUnitTetrahedron2BiUnitHexahedron_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: third = 1.0_DFP / 3.0_DFP
REAL(DFP) :: xu(3, 5), ans(3, 7), expected(3, 5)
INTEGER(I4B) :: nrow, ncol

! vertices and centroid of the unit tetrahedron
xu(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
xu(:, 2) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
xu(:, 3) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
xu(:, 4) = [0.0_DFP, 0.0_DFP, 1.0_DFP]
xu(:, 5) = 0.25_DFP

expected(:, 1) = [-1.0_DFP, -1.0_DFP, -1.0_DFP]
expected(:, 2) = [1.0_DFP, -1.0_DFP, -1.0_DFP]
expected(:, 3) = [-1.0_DFP, 1.0_DFP, -1.0_DFP]
expected(:, 4) = [-1.0_DFP, -1.0_DFP, 1.0_DFP]
expected(:, 5) = [0.0_DFP, -third, -0.5_DFP]

ans = 9.0_DFP
CALL FromUnitTetrahedron2BiUnitHexahedron_(xin=xu, ans=ans, nrow=nrow, &
                                           ncol=ncol)
CALL OK(nrow .EQ. 3_I4B .AND. ncol .EQ. 5_I4B, "nrow and ncol")
CALL OK(ALL(ABS(ans(:, 1:5) - expected) .LT. tol), "values")
CALL OK(ALL(ABS(ans(:, 1:5) - FromUnitTetrahedron2BiUnitHexahedron(xu)) &
            .LT. tol), "same as the function")
CALL OK(ALL(ans(:, 6:7) .EQ. 9.0_DFP), "rest is untouched")

END PROGRAM main
