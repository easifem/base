!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: SymSchurLargestEigenVal when the solver stops at maxIter
!
! Description:
!   Regression test for easifem/base#988. When dsaupd stops, the
!   routine must not return values from a failed or unconverged
!   iteration. It returns a converged eigenvalue or 0.
!
!   A is the 50 x 50 identity and B = diag(1, 2, ..., 50), so
!   S = transpose(B) inv(A) B = diag(1, 4, ..., 2500). With NCV = 4
!   and maxIter = 1 the Lanczos method does not converge, and dsaupd
!   returns info = 1. The routine prints a warning to stderr. The old
!   code still called dseupd and returned an unconverged value.
!
!   - Test 1: default maxIter, the routine converges to 2500.
!   - Test 2: maxIter = 1, one eigenvalue, the result is 2500 or 0.
!   - Test 3: maxIter = 1, two eigenvalues, each is converged or 0.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: LinSolve
USE CSRMatrix_Method, ONLY: SymSchurLargestEigenVal
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 50
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
REAL(DFP), PARAMETER :: lam1 = 2500.0_DFP, lam2 = 2401.0_DFP
!! the two largest eigenvalues of S

TYPE(CSRMatrix_) :: matA, matB
INTEGER(I4B) :: ii

CALL InitiateDiag(matA, [(1.0_DFP, ii=1, n)])
CALL InitiateDiag(matB, [(REAL(ii, DFP), ii=1, n)])
CALL Factor(matA)

! Test 1: default maxIter, the method converges
BLOCK
  REAL(DFP) :: ans

  ans = SymSchurLargestEigenVal(A=matA, B=matB)
  CALL OK(IsClose(ans, lam1), "default maxIter: ans = 2500")
END BLOCK

! Test 2: maxIter = 1, one eigenvalue, converged value or 0
BLOCK
  REAL(DFP) :: ans

  ans = SymSchurLargestEigenVal(A=matA, B=matB, NCV=4, maxIter=1)
  CALL OK(IsClose(ans, lam1) .OR. ans .EQ. 0.0_DFP, &
          "maxIter = 1: ans is 2500 or 0")
END BLOCK

! Test 3: maxIter = 1, two eigenvalues, converged values or 0
BLOCK
  REAL(DFP) :: ans(2)
  LOGICAL(LGT) :: isValid

  ans = SymSchurLargestEigenVal(A=matA, B=matB, nev=2, NCV=5, &
                                maxIter=1)
  isValid = .TRUE.
  DO ii = 1, 2
    IF (.NOT. (IsClose(ans(ii), lam1) .OR. IsClose(ans(ii), lam2) &
               .OR. ans(ii) .EQ. 0.0_DFP)) isValid = .FALSE.
  END DO
  CALL OK(isValid, "maxIter = 1, nev = 2: each value is converged or 0")
END BLOCK

CALL DEALLOCATE(matA)
CALL DEALLOCATE(matB)

CONTAINS

! True if a is equal to b up to the relative tolerance tol
FUNCTION IsClose(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a
  REAL(DFP), INTENT(IN) :: b
  LOGICAL(LGT) :: ans

  ans = ABS(a - b) .LT. tol * ABS(b)
END FUNCTION IsClose

! Factor A with SuperLU, so that the Schur products can use the factors
SUBROUTINE Factor(mat)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat

  REAL(DFP) :: b(SIZE(mat%csr%IA) - 1)
  INTEGER(I4B) :: info

  b = 1.0_DFP
  CALL LinSolve(A=mat, B=b, isFactored=.FALSE._LGT, info=info)
  CALL OK(info .EQ. 0, "LinSolve: A is factored")
END SUBROUTINE Factor

! Square CSR matrix with mat(i, i) = d(i), other entries zero
SUBROUTINE InitiateDiag(mat, d)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat
  REAL(DFP), INTENT(IN) :: d(:)

  INTEGER(I4B) :: IA(SIZE(d) + 1), JA(SIZE(d)), jj

  IA = [(jj, jj=1, SIZE(d) + 1)]
  JA = [(jj, jj=1, SIZE(d))]
  CALL Initiate(obj=mat, A=d, IA=IA, JA=JA, ncol=SIZE(d))
END SUBROUTINE InitiateDiag

END PROGRAM main
