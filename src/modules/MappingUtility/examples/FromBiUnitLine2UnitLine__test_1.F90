!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: FromBiUnitLine2UnitLine_ maps the biunit line without allocation

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MappingUtility, ONLY: FromBiUnitLine2UnitLine
USE MappingUtility, ONLY: FromBiUnitLine2UnitLine_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: xin(3), ans(5)
INTEGER(I4B) :: tsize

xin = [-1.0_DFP, 0.5_DFP, 1.0_DFP]

ans = 9.0_DFP
CALL FromBiUnitLine2UnitLine_(xin=xin, ans=ans, tsize=tsize)
CALL OK(tsize .EQ. 3_I4B, "tsize")
CALL OK(ALL(ABS(ans(1:3) - [0.0_DFP, 0.75_DFP, 1.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(ABS(ans(1:3) - FromBiUnitLine2UnitLine(xin)) .LT. tol), &
        "same as the function")
CALL OK(ALL(ans(4:5) .EQ. 9.0_DFP), "rest is untouched")

END PROGRAM main
