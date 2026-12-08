!> author: Vikas Sharma, Ph.D.
! date: 2026-12-07
! summary: Legendre basis values at one point for a high order (120).
!
! The routine keeps the values in a work array of `order + 1` entries,
! so any order works. At the end points the Legendre polynomials are
! P_n(1) = 1 and P_n(-1) = (-1)**n.

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LineInterpolationUtility, ONLY: BasisEvalAll_Line
USE LineInterpolationUtility, ONLY: BasisEvalAll_Line_
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: order = 120
INTEGER(I4B) :: ii
REAL(DFP) :: alt(order + 1)

alt = [((-1.0_DFP)**ii, ii=0, order)]

! Test 1: function, Legendre values at x = 1
BLOCK
  REAL(DFP) :: y(order + 1)
  y = BasisEvalAll_Line(order=order, x=1.0_DFP, refLine="BIUNIT", &
                        basisType=poly%Legendre)
  CALL OK(MAXVAL(ABS(y - 1.0_DFP)) < tol, "Legendre order 120 at x = 1")
END BLOCK

! Test 2: subroutine, Legendre values at x = -1
BLOCK
  REAL(DFP) :: y(order + 1)
  INTEGER(I4B) :: tsize
  CALL BasisEvalAll_Line_(order=order, x=-1.0_DFP, ans=y, tsize=tsize, &
                          refLine="BIUNIT", basisType=poly%Legendre)
  CALL OK(tsize == order + 1, "Legendre order 120: 121 values")
  CALL OK(MAXVAL(ABS(y - alt)) < tol, "Legendre order 120 at x = -1")
END BLOCK

END PROGRAM main
