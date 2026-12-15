!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: UnscaledLobattoMonomialExpansionAll keeps the x term for n = 0

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoEvalAll
USE UnscaledLobattoPolynomialUtility, ONLY: &
  UnscaledLobattoMonomialExpansionAll
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: n = 0 gives a 2 x 1 matrix with column [1/2, -1/2]
BLOCK
  REAL(DFP), ALLOCATABLE :: c(:, :)
  c = UnscaledLobattoMonomialExpansionAll(n=0_I4B)
  CALL OK(SIZE(c, 1) .EQ. 2 .AND. SIZE(c, 2) .EQ. 1, &
          "n=0: two rows, one column")
  IF (SIZE(c, 1) .EQ. 2 .AND. SIZE(c, 2) .EQ. 1) THEN
    CALL OK(MAXVAL(ABS(c(:, 1) - [0.5_DFP, -0.5_DFP])) .LT. tol, &
            "n=0: coefficients 1/2 and -1/2")
  END IF
END BLOCK

! Test 2: n = 0 evaluates to 0.25 at x = 0.5
BLOCK
  REAL(DFP), ALLOCATABLE :: c(:, :)
  REAL(DFP) :: val, y(1)
  INTEGER(I4B) :: kk

  c = UnscaledLobattoMonomialExpansionAll(n=0_I4B)
  val = 0.0_DFP
  DO kk = 1, SIZE(c, 1)
    val = val + c(kk, 1) * 0.5_DFP**(kk - 1)
  END DO
  y = UnscaledLobattoEvalAll(n=0_I4B, x=0.5_DFP)
  CALL OK(ABS(val - 0.25_DFP) .LT. tol .AND. ABS(val - y(1)) .LT. tol, &
          "n=0: value 0.25 at x = 0.5")
END BLOCK

END PROGRAM main
