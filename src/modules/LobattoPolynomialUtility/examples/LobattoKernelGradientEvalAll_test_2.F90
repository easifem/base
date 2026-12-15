!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: LobattoKernelGradientEvalAll against the product rule

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LobattoPolynomialUtility, ONLY: LobattoGradientEval
USE LobattoPolynomialUtility, ONLY: LobattoKernelEvalAll
USE LobattoPolynomialUtility, ONLY: LobattoKernelGradientEvalAll
USE LobattoPolynomialUtility, ONLY: LobattoKernelGradientEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(4) = [-1.0_DFP, -0.3_DFP, 0.2_DFP, 0.8_DFP]

! Test 1: derivative of kernel * (1-x^2)/4 is the Lobatto derivative
BLOCK
  REAL(DFP) :: y(4, 0:8), dy(4, 0:8)
  INTEGER(I4B) :: jj
  y = LobattoKernelEvalAll(n=8_I4B, x=x)
  dy = LobattoKernelGradientEvalAll(n=8_I4B, x=x)
  DO jj = 0, 8
    CALL OK(MAXVAL(ABS(0.25_DFP * (1.0_DFP - x**2) * dy(:, jj) &
                       - 0.5_DFP * x * y(:, jj) &
                       - LobattoGradientEval(n=jj + 2_I4B, x=x))) .LT. tol, &
            "product rule")
  END DO
END BLOCK

! Test 2: closed forms of the first three derivatives
BLOCK
  REAL(DFP) :: dy(4, 0:2)
  dy = LobattoKernelGradientEvalAll(n=2_I4B, x=x)
  CALL OK(MAXVAL(ABS(dy(:, 0))) .LT. tol, "derivative of kernel 0")
  CALL OK(MAXVAL(ABS(dy(:, 1) + SQRT(10.0_DFP))) .LT. tol, &
          "derivative of kernel 1")
  CALL OK(MAXVAL(ABS(dy(:, 2) + 5.0_DFP * SQRT(3.5_DFP) * x)) .LT. tol, &
          "derivative of kernel 2")
END BLOCK

! Test 3: the function and the subroutine agree
BLOCK
  REAL(DFP) :: dy(4, 0:5)
  INTEGER(I4B) :: nrow, ncol
  CALL LobattoKernelGradientEvalAll_(n=5_I4B, x=x, ans=dy, nrow=nrow, &
                                     ncol=ncol)
  CALL OK(nrow .EQ. 4_I4B .AND. ncol .EQ. 6_I4B, "nrow and ncol")
  CALL OK(MAXVAL(ABS(dy - LobattoKernelGradientEvalAll(n=5_I4B, x=x))) &
          .LT. tol, "function and subroutine agree")
END BLOCK

END PROGRAM main
