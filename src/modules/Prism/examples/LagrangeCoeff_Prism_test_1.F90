!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing LagrangeCoeff_Prism with a given Vandermonde matrix
!
! The overloads tested here solve V c = e_i for a given matrix V.
! They do not depend on the prism node layout.

PROGRAM main
USE GE_LUMethods, ONLY: GetLU
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE PrismInterpolationUtility, ONLY: LagrangeCoeff_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: v(2, 2)

v = RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 3.0_DFP], [2, 2])

! Test 1: Vandermonde matrix given, coefficients of polynomial 1
BLOCK
  REAL(DFP) :: ans(2)
  ans = LagrangeCoeff_Prism(order=1, i=1, v=v, isVandermonde=.TRUE._LGT)
  CALL OK(ALL(ABS(MATMUL(v, ans) - [1.0_DFP, 0.0_DFP]) .LT. tol), &
          "V c = e_1")
  CALL OK(ALL(ABS(ans - [0.6_DFP, -0.2_DFP]) .LT. tol), "c for i = 1")
END BLOCK

! Test 2: LU factors given, coefficients of polynomial 2
BLOCK
  REAL(DFP) :: lu(2, 2), ans(2)
  INTEGER(I4B) :: ipiv(2), info
  lu = v
  CALL GetLU(A=lu, IPIV=ipiv, info=info)
  ans = LagrangeCoeff_Prism(order=1, i=2, v=lu, ipiv=ipiv)
  CALL OK(ALL(ABS(MATMUL(v, ans) - [0.0_DFP, 1.0_DFP]) .LT. tol), &
          "V c = e_2 from LU factors")
  CALL OK(ALL(ABS(ans - [-0.2_DFP, 0.4_DFP]) .LT. tol), "c for i = 2")
END BLOCK

END PROGRAM main
