!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalEvalAll_ at many points in a larger array

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalEvalAll_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
REAL(DFP), PARAMETER :: marker = -99.0_DFP
REAL(DFP) :: x(3), ans(5, 6)
INTEGER(I4B) :: nrow, ncol

x = [-0.5_DFP, 0.1_DFP, 0.7_DFP]

! Test 1: active block
ans = marker
CALL UltrasphericalEvalAll_(n=3_I4B, lambda=lambda, x=x, ans=ans, &
                            nrow=nrow, ncol=ncol)
CALL OK(nrow .EQ. 3, "nrow is SIZE(x)")
CALL OK(ncol .EQ. 4, "ncol is n+1")
CALL OK(MAXVAL(ABS(ans(1:3, 1) - 1.0_DFP)) .LT. tol, "column 1")
CALL OK(MAXVAL(ABS(ans(1:3, 2) - 2.0_DFP * x)) .LT. tol, "column 2")
CALL OK(MAXVAL(ABS(ans(1:3, 3) - 4.0_DFP * x**2 + 1.0_DFP)) .LT. tol, &
        "column 3")
CALL OK(MAXVAL(ABS(ans(1:3, 4) - 8.0_DFP * x**3 + 4.0_DFP * x)) &
        .LT. tol, "column 4")

! Test 2: entries outside the active block are not part of the result
CALL OK(ALL(ABS(ans(4:5, :) - marker) .LT. tol), &
        "rows after nrow are unchanged")
CALL OK(ALL(ABS(ans(:, 5:6) - marker) .LT. tol), &
        "columns after ncol are unchanged")

! Test 3: n=0 sets one column
CALL UltrasphericalEvalAll_(n=0_I4B, lambda=lambda, x=x, ans=ans, &
                            nrow=nrow, ncol=ncol)
CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 1, "sizes for n=0")
CALL OK(MAXVAL(ABS(ans(1:3, 1) - 1.0_DFP)) .LT. tol, "values for n=0")

! Test 4: negative n gives zero sizes
CALL UltrasphericalEvalAll_(n=-1_I4B, lambda=lambda, x=x, ans=ans, &
                            nrow=nrow, ncol=ncol)
CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "sizes for negative n")
END PROGRAM main
