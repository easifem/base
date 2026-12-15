!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Testing that JacobiEvalSum, JacobiGradientEval,
!          JacobiGradientEvalSum and JacobiEvalAll return 0 for
!          invalid input (n < 0, alpha <= -1 or beta <= -1)

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiEvalAll
USE JacobiPolynomialUtility, ONLY: JacobiEvalSum
USE JacobiPolynomialUtility, ONLY: JacobiGradientEval
USE JacobiPolynomialUtility, ONLY: JacobiGradientEvalSum
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: x0 = 0.3_DFP
REAL(DFP) :: coeff(0:2), empty(0:-1), x(3)

coeff = [1.0_DFP, 2.0_DFP, 3.0_DFP]
x = [-0.5_DFP, 0.0_DFP, 0.5_DFP]

! Test 1: JacobiEvalSum with n < 0 is 0 (the issue reproducer)
BLOCK
  REAL(DFP) :: ans(3), ans0
  ans0 = JacobiEvalSum(n=-1_I4B, alpha=0.0_DFP, beta=0.0_DFP, x=0.0_DFP, &
                       coeff=empty)
  CALL OK(ans0 .EQ. 0.0_DFP, "JacobiEvalSum, scalar x, n=-1")
  ans = JacobiEvalSum(n=-1_I4B, alpha=0.0_DFP, beta=0.0_DFP, x=x, &
                      coeff=empty)
  CALL OK(ALL(ans .EQ. 0.0_DFP), "JacobiEvalSum, vector x, n=-1")
END BLOCK

! Test 2: JacobiEvalSum with alpha <= -1 or beta <= -1 is 0
BLOCK
  REAL(DFP) :: ans(3), ans0
  ans0 = JacobiEvalSum(n=2_I4B, alpha=-1.5_DFP, beta=0.0_DFP, x=x0, &
                       coeff=coeff)
  CALL OK(ans0 .EQ. 0.0_DFP, "JacobiEvalSum, scalar x, alpha=-1.5")
  ans = JacobiEvalSum(n=2_I4B, alpha=0.0_DFP, beta=-1.0_DFP, x=x, &
                      coeff=coeff)
  CALL OK(ALL(ans .EQ. 0.0_DFP), "JacobiEvalSum, vector x, beta=-1")
END BLOCK

! Test 3: JacobiGradientEval with alpha <= -1 or beta <= -1 is 0
BLOCK
  REAL(DFP) :: ans(3), ans0
  ans0 = JacobiGradientEval(n=2_I4B, alpha=-1.5_DFP, beta=0.0_DFP, x=x0)
  CALL OK(ans0 .EQ. 0.0_DFP, "JacobiGradientEval, scalar x, alpha=-1.5")
  ans = JacobiGradientEval(n=2_I4B, alpha=0.0_DFP, beta=-1.5_DFP, x=x)
  CALL OK(ALL(ans .EQ. 0.0_DFP), "JacobiGradientEval, vector x, beta=-1.5")
END BLOCK

! Test 4: JacobiGradientEvalSum without k, invalid input is 0
BLOCK
  REAL(DFP) :: ans(3), ans0
  ans0 = JacobiGradientEvalSum(n=-1_I4B, alpha=0.0_DFP, beta=0.0_DFP, &
                               x=x0, coeff=empty)
  CALL OK(ans0 .EQ. 0.0_DFP, "JacobiGradientEvalSum, scalar x, n=-1")
  ans = JacobiGradientEvalSum(n=2_I4B, alpha=-1.5_DFP, beta=0.0_DFP, &
                              x=x, coeff=coeff)
  CALL OK(ALL(ans .EQ. 0.0_DFP), &
          "JacobiGradientEvalSum, vector x, alpha=-1.5")
END BLOCK

! Test 5: JacobiGradientEvalSum with k, invalid input is 0
BLOCK
  REAL(DFP) :: ans(3), ans0
  ans0 = JacobiGradientEvalSum(n=2_I4B, alpha=0.0_DFP, beta=-1.5_DFP, &
                               x=x0, coeff=coeff, k=1_I4B)
  CALL OK(ans0 .EQ. 0.0_DFP, "JacobiGradientEvalSum, scalar x, k=1")
  ans = JacobiGradientEvalSum(n=-1_I4B, alpha=0.0_DFP, beta=0.0_DFP, &
                              x=x, coeff=empty, k=1_I4B)
  CALL OK(ALL(ans .EQ. 0.0_DFP), "JacobiGradientEvalSum, vector x, k=1")
END BLOCK

! Test 6: JacobiEvalAll with alpha <= -1 or beta <= -1 is 0
BLOCK
  REAL(DFP) :: ans(3, 3), ans0(3)
  ans0 = JacobiEvalAll(n=2_I4B, alpha=-1.5_DFP, beta=0.0_DFP, x=x0)
  CALL OK(ALL(ans0 .EQ. 0.0_DFP), "JacobiEvalAll, scalar x, alpha=-1.5")
  ans = JacobiEvalAll(n=2_I4B, alpha=0.0_DFP, beta=-1.5_DFP, x=x)
  CALL OK(ALL(ans .EQ. 0.0_DFP), "JacobiEvalAll, vector x, beta=-1.5")
END BLOCK

END PROGRAM main
