!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Each kernel times (1-x^2)/4 is a Lobatto polynomial

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LobattoPolynomialUtility, ONLY: LobattoEval
USE LobattoPolynomialUtility, ONLY: LobattoKernelEvalAll
USE LobattoPolynomialUtility, ONLY: LobattoKernelEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: x(4) = [-1.0_DFP, -0.3_DFP, 0.2_DFP, 0.8_DFP]

! Test 1: kernel jj times (1-x^2)/4 is the polynomial of degree jj+2
BLOCK
  REAL(DFP) :: y(4, 0:8)
  INTEGER(I4B) :: jj
  y = LobattoKernelEvalAll(n=8_I4B, x=x)
  DO jj = 0, 8
    CALL OK(MAXVAL(ABS(0.25_DFP * (1.0_DFP - x**2) * y(:, jj) &
                       - LobattoEval(n=jj + 2_I4B, x=x))) .LT. tol, &
            "kernel gives the Lobatto polynomial")
  END DO
END BLOCK

! Test 2: closed forms of the first three kernels
BLOCK
  REAL(DFP) :: y(4, 0:2)
  y = LobattoKernelEvalAll(n=2_I4B, x=x)
  CALL OK(MAXVAL(ABS(y(:, 0) + SQRT(6.0_DFP))) .LT. tol, "kernel 0")
  CALL OK(MAXVAL(ABS(y(:, 1) + SQRT(10.0_DFP) * x)) .LT. tol, "kernel 1")
  CALL OK(MAXVAL(ABS(y(:, 2) + 0.5_DFP * SQRT(3.5_DFP) &
                     * (5.0_DFP * x**2 - 1.0_DFP))) .LT. tol, "kernel 2")
END BLOCK

! Test 3: n = 0 and the size of the result
BLOCK
  REAL(DFP) :: y(4, 0:0)
  INTEGER(I4B) :: nrow, ncol
  CALL LobattoKernelEvalAll_(n=0_I4B, x=x, ans=y, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4_I4B .AND. ncol .EQ. 1_I4B, "n=0: nrow and ncol")
  CALL OK(MAXVAL(ABS(y(:, 0) + SQRT(6.0_DFP))) .LT. tol, "n=0: value")
END BLOCK

END PROGRAM main
