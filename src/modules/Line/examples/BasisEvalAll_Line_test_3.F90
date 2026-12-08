!> author: Vikas Sharma, Ph.D.
! date: 2026-12-07
! summary: Basis values at one point with refLine "BIUNIT" in any case.
!
! In a debug build the routine checks the first letter of `refLine`.
! A valid `refLine` must pass the check, also in lower case.

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LineInterpolationUtility, ONLY: BasisEvalAll_Line
USE LineInterpolationUtility, ONLY: BasisEvalAll_Line_
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: x = 0.5_DFP
REAL(DFP), PARAMETER :: ymono(3) = [1.0_DFP, 0.5_DFP, 0.25_DFP]
REAL(DFP), PARAMETER :: yleg(3) = [1.0_DFP, 0.5_DFP, -0.125_DFP]

! Test 1: function, refLine "BIUNIT"
BLOCK
  REAL(DFP) :: y(3)
  y = BasisEvalAll_Line(order=2_I4B, x=x, refLine="BIUNIT")
  CALL OK(MAXVAL(ABS(y - ymono)) < tol, "refLine BIUNIT: monomials")
END BLOCK

! Test 2: subroutine, refLine "biunit" in lower case
BLOCK
  REAL(DFP) :: y(3)
  INTEGER(I4B) :: tsize
  CALL BasisEvalAll_Line_(order=2_I4B, x=x, ans=y, tsize=tsize, &
                          refLine="biunit", basisType=poly%Legendre)
  CALL OK(tsize == 3, "refLine biunit: three values")
  CALL OK(MAXVAL(ABS(y - yleg)) < tol, "refLine biunit: Legendre")
END BLOCK

END PROGRAM main
