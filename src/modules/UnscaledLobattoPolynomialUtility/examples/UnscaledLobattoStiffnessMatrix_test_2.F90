!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Compare the stiffness matrix with exact integrals of monomials.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UnscaledLobattoPolynomialUtility, ONLY: &
  UnscaledLobattoMonomialExpansionAll
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoStiffnessMatrix
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: n = 0 gives the first endpoint function only
BLOCK
  REAL(DFP) :: a(1, 1)
  a = UnscaledLobattoStiffnessMatrix(n=0_I4B)
  CALL OK(ABS(a(1, 1) - 0.5_DFP) .LT. tol, "n = 0")
END BLOCK

! Test 2: all entries for n = 1 to 6
CALL CheckStiffnessMatrix(1_I4B, "n = 1")
CALL CheckStiffnessMatrix(2_I4B, "n = 2")
CALL CheckStiffnessMatrix(3_I4B, "n = 3")
CALL CheckStiffnessMatrix(4_I4B, "n = 4")
CALL CheckStiffnessMatrix(5_I4B, "n = 5")
CALL CheckStiffnessMatrix(6_I4B, "n = 6")

CONTAINS

! Integrate products of the differentiated expansions from -1 to 1
SUBROUTINE CheckStiffnessMatrix(n, msg)
  INTEGER(I4B), INTENT(IN) :: n
  CHARACTER(*), INTENT(IN) :: msg
  REAL(DFP) :: a(n + 1, n + 1), c(n + 1, n + 1), expected(n + 1, n + 1)
  REAL(DFP) :: factor
  INTEGER(I4B) :: ii, jj, kk, ll

  c = UnscaledLobattoMonomialExpansionAll(n=n)
  expected = 0.0_DFP
  DO jj = 1, n + 1
    DO ii = 1, n + 1
      DO ll = 2, n + 1
        DO kk = 2, n + 1
          IF (MOD(kk + ll, 2) .EQ. 0) THEN
            factor = REAL((kk - 1) * (ll - 1), KIND=DFP)
            expected(ii, jj) = expected(ii, jj) &
                               + factor * c(kk, ii) * c(ll, jj) * 2.0_DFP &
                               / REAL(kk + ll - 3, KIND=DFP)
          END IF
        END DO
      END DO
    END DO
  END DO

  a = UnscaledLobattoStiffnessMatrix(n=n)
  CALL OK(MAXVAL(ABS(a - expected)) .LT. tol, msg)
END SUBROUTINE CheckStiffnessMatrix
END PROGRAM main
