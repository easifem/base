!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: LobattoMonomialExpansionAll keeps the x term for n = 0

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LobattoPolynomialUtility, ONLY: LobattoEval
USE LobattoPolynomialUtility, ONLY: LobattoMonomialExpansionAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: n = 0 gives a 2 x 1 matrix with column [1/2, -1/2]
BLOCK
  REAL(DFP), ALLOCATABLE :: c(:, :)
  c = LobattoMonomialExpansionAll(n=0_I4B)
  CALL OK(SIZE(c, 1) .EQ. 2 .AND. SIZE(c, 2) .EQ. 1, "n=0: shape 2 x 1")
  IF (SIZE(c, 1) .EQ. 2) THEN
    CALL OK(MAXVAL(ABS(c(:, 1) - [0.5_DFP, -0.5_DFP])) .LT. tol, &
            "n=0: coefficients 1/2 and -1/2")
  END IF
END BLOCK

! Test 2: n = 4 is square and every column matches LobattoEval
BLOCK
  REAL(DFP), ALLOCATABLE :: c(:, :)
  REAL(DFP) :: x, val, err
  INTEGER(I4B) :: ii, jj, kk

  c = LobattoMonomialExpansionAll(n=4_I4B)
  CALL OK(SIZE(c, 1) .EQ. 5 .AND. SIZE(c, 2) .EQ. 5, "n=4: shape 5 x 5")
  err = 0.0_DFP
  DO jj = 1, SIZE(c, 2)
    DO ii = 0, 8
      x = -1.0_DFP + 0.25_DFP * REAL(ii, KIND=DFP)
      val = 0.0_DFP
      DO kk = 1, SIZE(c, 1)
        val = val + c(kk, jj) * x**(kk - 1)
      END DO
      err = MAX(err, ABS(val - LobattoEval(n=jj - 1, x=x)))
    END DO
  END DO
  CALL OK(err .LT. 1.0E-10_DFP, "n=4: columns match LobattoEval")
END BLOCK

END PROGRAM main
