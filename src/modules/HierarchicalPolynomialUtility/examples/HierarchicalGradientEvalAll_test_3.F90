!> author: Vikas Sharma, Ph.D.
! date: 2026-12-09
! summary: Line gradients without the unused face and edge arguments.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line
USE HierarchicalPolynomialUtility, ONLY: HierarchicalGradientEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP) :: x(1, 3)
REAL(DFP), ALLOCATABLE :: y(:, :, :)

! A Line reads only cellOrder and cellOrient.
! faceOrder, edgeOrder, faceOrient and edgeOrient are left out.
x(1, :) = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
y = HierarchicalGradientEvalAll(elemType=Line, xij=x, &
                                domainName="BIUNIT", cellOrder=[1_I4B], &
                                cellOrient=[1_I4B])

! Test 1: two linear functions, three points, one direction
CALL OK(SIZE(y, 1) == 3 .AND. SIZE(y, 2) == 2 .AND. SIZE(y, 3) == 1, &
        "Line: shape of ans")

! Test 2: the gradients of (1-x)/2 and (1+x)/2 are -1/2 and 1/2
CALL OK(MAXVAL(ABS(y(:, 1, 1) + 0.5_DFP)) < tol, "Line: d/dx (1-x)/2")
CALL OK(MAXVAL(ABS(y(:, 2, 1) - 0.5_DFP)) < tol, "Line: d/dx (1+x)/2")
END PROGRAM main
