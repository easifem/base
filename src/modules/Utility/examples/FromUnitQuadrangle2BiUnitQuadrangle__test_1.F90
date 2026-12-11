!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: FromUnitQuadrangle2BiUnitQuadrangle_ without allocation

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MappingUtility, ONLY: FromUnitQuadrangle2BiUnitQuadrangle
USE MappingUtility, ONLY: FromUnitQuadrangle2BiUnitQuadrangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: xin(3, 2), ans(3, 4), expected(2, 2)
INTEGER(I4B) :: nrow, ncol

! the third row is a quadrature weight, it is skipped
xin = RESHAPE([0.0_DFP, 1.0_DFP, 7.0_DFP, 0.25_DFP, 0.5_DFP, 7.0_DFP], &
              [3_I4B, 2_I4B])
expected = RESHAPE([-1.0_DFP, 1.0_DFP, -0.5_DFP, 0.0_DFP], [2_I4B, 2_I4B])

ans = 9.0_DFP
CALL FromUnitQuadrangle2BiUnitQuadrangle_(xin=xin, ans=ans, nrow=nrow, &
                                          ncol=ncol)
CALL OK(nrow .EQ. 2_I4B .AND. ncol .EQ. 2_I4B, "nrow and ncol")
CALL OK(ALL(ABS(ans(1:2, 1:2) - expected) .LT. tol), "values")
CALL OK(ALL(ans(3, :) .EQ. 9.0_DFP) .AND. ALL(ans(:, 3:4) .EQ. 9.0_DFP), &
        "rest is untouched")
CALL OK(ALL(ABS(FromUnitQuadrangle2BiUnitQuadrangle(xin) - expected) &
            .LT. tol), "same as the function")

END PROGRAM main
