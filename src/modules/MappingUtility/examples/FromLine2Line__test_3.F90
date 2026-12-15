!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: FromLine2Line_ returns the number of entries written

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MappingUtility, ONLY: FromLine2Line_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: xin(3), ans(5)
INTEGER(I4B) :: tsize

xin = [-1.0_DFP, 0.0_DFP, 1.0_DFP]

ans = 9.0_DFP
CALL FromLine2Line_(xin=xin, ans=ans, from="B", to="U", tsize=tsize)
CALL OK(tsize .EQ. 3_I4B, "tsize")
CALL OK(ALL(ABS(ans(1:tsize) - [0.0_DFP, 0.5_DFP, 1.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(ans(4:5) .EQ. 9.0_DFP), "rest is untouched")

CALL FromLine2Line_(xin=xin, ans=ans, from="X", to="U", tsize=tsize)
CALL OK(tsize .EQ. 0_I4B, "unknown names give tsize = 0")

END PROGRAM main
