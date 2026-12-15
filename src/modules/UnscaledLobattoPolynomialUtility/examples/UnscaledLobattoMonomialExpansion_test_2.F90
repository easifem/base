!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: UnscaledLobattoMonomialExpansion keeps the x term for n = 0

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoEval
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoMonomialExpansion
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B) :: order

! Test 1: n = 0 gives (1 - x) / 2 = [1/2, -1/2]
BLOCK
  REAL(DFP), ALLOCATABLE :: c(:)
  c = UnscaledLobattoMonomialExpansion(n=0_I4B)
  CALL OK(SIZE(c) .EQ. 2, "n=0: two coefficients")
  IF (SIZE(c) .EQ. 2) THEN
    CALL OK(MAXVAL(ABS(c - [0.5_DFP, -0.5_DFP])) .LT. tol, &
            "n=0: coefficients 1/2 and -1/2")
  END IF
END BLOCK

! Test 2: the monomial form matches UnscaledLobattoEval for n = 0 to 6
DO order = 0, 6
  CALL CheckEval(order)
END DO

CONTAINS

SUBROUTINE CheckEval(n)
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP), ALLOCATABLE :: c(:)
  REAL(DFP) :: x, val, err
  INTEGER(I4B) :: ii, kk

  c = UnscaledLobattoMonomialExpansion(n=n)
  err = 0.0_DFP
  DO ii = 0, 8
    x = -1.0_DFP + 0.25_DFP * REAL(ii, KIND=DFP)
    val = 0.0_DFP
    DO kk = 1, SIZE(c)
      val = val + c(kk) * x**(kk - 1)
    END DO
    err = MAX(err, ABS(val - UnscaledLobattoEval(n=n, x=x)))
  END DO
  CALL OK(err .LT. 1.0E-10_DFP, &
          "monomial form matches UnscaledLobattoEval")
END SUBROUTINE CheckEval

END PROGRAM main
