!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing LagrangeCoeff_Prism_ with a given Vandermonde matrix
!
! The overloads tested here write the solution of V c = e_i into a
! caller array and return its size.

PROGRAM main
USE GE_LUMethods, ONLY: GetLU
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE PrismInterpolationUtility, ONLY: LagrangeCoeff_Prism_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: v(2, 2)

v = RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 3.0_DFP], [2, 2])

! Test 1: Vandermonde matrix given, ans is larger than needed
BLOCK
  REAL(DFP) :: ans(4)
  INTEGER(I4B) :: tsize
  ans = -1.0_DFP
  CALL LagrangeCoeff_Prism_(order=1, i=1, v=v, isVandermonde=.TRUE._LGT, &
                            ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 2, "tsize is 2")
  CALL OK(ALL(ABS(ans(1:2) - [0.6_DFP, -0.2_DFP]) .LT. tol), &
          "c for i = 1")
  CALL OK(ALL(ans(3:4) .EQ. -1.0_DFP), "entries after tsize untouched")
END BLOCK

! Test 2: LU factors given
BLOCK
  REAL(DFP) :: lu(2, 2), ans(2)
  INTEGER(I4B) :: ipiv(2), info, tsize
  lu = v
  CALL GetLU(A=lu, IPIV=ipiv, info=info)
  CALL LagrangeCoeff_Prism_(order=1, i=2, v=lu, ipiv=ipiv, ans=ans, &
                            tsize=tsize)
  CALL OK(tsize .EQ. 2, "tsize is 2 from LU factors")
  CALL OK(ALL(ABS(MATMUL(v, ans) - [0.0_DFP, 1.0_DFP]) .LT. tol), &
          "V c = e_2 from LU factors")
END BLOCK

END PROGRAM main
