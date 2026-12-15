!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: FromBiUnitTetrahedron2BiUnitHexahedron_ without allocation

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MappingUtility, ONLY: FromBiUnitTetrahedron2BiUnitHexahedron
USE MappingUtility, ONLY: FromBiUnitTetrahedron2BiUnitHexahedron_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: third = 1.0_DFP / 3.0_DFP
REAL(DFP) :: xb(3, 5), ans(4, 6)
INTEGER(I4B) :: nrow, ncol

! vertices and centroid of the biunit tetrahedron
xb(:, 1) = [-1.0_DFP, -1.0_DFP, -1.0_DFP]
xb(:, 2) = [1.0_DFP, -1.0_DFP, -1.0_DFP]
xb(:, 3) = [-1.0_DFP, 1.0_DFP, -1.0_DFP]
xb(:, 4) = [-1.0_DFP, -1.0_DFP, 1.0_DFP]
xb(:, 5) = -0.5_DFP

ans = 9.0_DFP
CALL FromBiUnitTetrahedron2BiUnitHexahedron_(xin=xb, ans=ans, nrow=nrow, &
                                             ncol=ncol)
CALL OK(nrow .EQ. 3_I4B .AND. ncol .EQ. 5_I4B, "nrow and ncol")
! the vertices of the tetrahedron are vertices of the cube
CALL OK(ALL(ABS(ans(1:3, 1:4) - xb(:, 1:4)) .LT. tol), "vertices")
CALL OK(ALL(ABS(ans(1:3, 5) - [0.0_DFP, -third, -0.5_DFP]) .LT. tol), &
        "centroid")
CALL OK(ALL(ABS(ans(1:3, 1:5) - FromBiUnitTetrahedron2BiUnitHexahedron(xb)) &
            .LT. tol), "same as the function")
CALL OK(ALL(ans(4, :) .EQ. 9.0_DFP) .AND. ALL(ans(:, 6) .EQ. 9.0_DFP), &
        "rest is untouched")

END PROGRAM main
