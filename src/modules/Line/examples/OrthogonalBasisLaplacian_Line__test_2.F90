!> author: Vikas Sharma, Ph.D.
! date: 2026-12-07
! summary: OrthogonalBasisLaplacian_Line_ on the unit line.
!
! A unit line point u maps to x = 2u - 1, so d2/du2 = 4 d2/dx2.
! For the monomials (x**2)'' = 2 and (x**3)'' = 6x, so on the unit line
! the second derivatives are 8 and 24x.

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LineInterpolationUtility, ONLY: OrthogonalBasisLaplacian_Line_
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xu(1, 3), xb(3), y(3, 4)
INTEGER(I4B) :: nrow, ncol

xu(1, :) = [0.25_DFP, 0.5_DFP, 0.75_DFP]
xb = 2.0_DFP * xu(1, :) - 1.0_DFP

CALL OrthogonalBasisLaplacian_Line_(order=3_I4B, xij=xu, refLine="UNIT", &
                                    basisType=poly%Monomial, ans=y, &
                                    nrow=nrow, ncol=ncol)

! Test 1: dimensions
CALL OK(nrow == 3 .AND. ncol == 4, "UNIT: nrow is 3 and ncol is 4")

! Test 2: 1 and x have zero second derivative
CALL OK(MAXVAL(ABS(y(:, 1:2))) < tol, "UNIT: modes 0 and 1 are zero")

! Test 3: second derivative of x**2 with respect to u is 8
CALL OK(MAXVAL(ABS(y(:, 3) - 8.0_DFP)) < tol, "UNIT: (x**2)'' is 8")

! Test 4: second derivative of x**3 with respect to u is 24x
CALL OK(MAXVAL(ABS(y(:, 4) - 24.0_DFP * xb)) < tol, &
        "UNIT: (x**3)'' is 24x")

END PROGRAM main
