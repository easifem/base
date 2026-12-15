!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: FromBiUnitTetrahedron2Tetrahedron_ without allocation

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MappingUtility, ONLY: FromBiUnitTetrahedron2Tetrahedron
USE MappingUtility, ONLY: FromBiUnitTetrahedron2Tetrahedron_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: xin(3, 5), ans(4, 6), x1(3), x2(3), x3(3), x4(3)
INTEGER(I4B) :: nrow, ncol

x1 = [1.0_DFP, 1.0_DFP, 1.0_DFP]
x2 = [3.0_DFP, 1.0_DFP, 1.0_DFP]
x3 = [1.0_DFP, 4.0_DFP, 1.0_DFP]
x4 = [1.0_DFP, 1.0_DFP, 5.0_DFP]

! vertices and centroid of the biunit tetrahedron
xin(:, 1) = [-1.0_DFP, -1.0_DFP, -1.0_DFP]
xin(:, 2) = [1.0_DFP, -1.0_DFP, -1.0_DFP]
xin(:, 3) = [-1.0_DFP, 1.0_DFP, -1.0_DFP]
xin(:, 4) = [-1.0_DFP, -1.0_DFP, 1.0_DFP]
xin(:, 5) = -0.5_DFP

ans = 9.0_DFP
CALL FromBiUnitTetrahedron2Tetrahedron_(xin=xin, x1=x1, x2=x2, x3=x3, &
                                        x4=x4, ans=ans, nrow=nrow, ncol=ncol)
CALL OK(nrow .EQ. 3_I4B .AND. ncol .EQ. 5_I4B, "nrow and ncol")
CALL OK(ALL(ABS(ans(1:3, 1) - x1) .LT. tol), "vertex 1")
CALL OK(ALL(ABS(ans(1:3, 2) - x2) .LT. tol), "vertex 2")
CALL OK(ALL(ABS(ans(1:3, 3) - x3) .LT. tol), "vertex 3")
CALL OK(ALL(ABS(ans(1:3, 4) - x4) .LT. tol), "vertex 4")
CALL OK(ALL(ABS(ans(1:3, 5) - 0.25_DFP * (x1 + x2 + x3 + x4)) .LT. tol), &
        "centroid")
CALL OK(ALL(ABS(ans(1:3, 1:5) - &
                FromBiUnitTetrahedron2Tetrahedron(xin, x1, x2, x3, x4)) &
            .LT. tol), "same as the function")
CALL OK(ALL(ans(4, :) .EQ. 9.0_DFP) .AND. ALL(ans(:, 6) .EQ. 9.0_DFP), &
        "rest is untouched")

END PROGRAM main
