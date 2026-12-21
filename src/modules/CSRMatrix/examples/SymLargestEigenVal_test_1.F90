!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: SymLargestEigenVal of a CSR matrix (Lanczos, mode 1)
!
! Description:
!   The matrix is the 1D Laplacian tridiag(-1, 2, -1) of size n = 10.
!   Its eigenvalues are 2 - 2 cos(k pi / (n + 1)), k = 1, ..., n.
!   The largest eigenvalue, the three largest eigenvalues, and the
!   effect of `which = "LM"` on a shifted (indefinite) matrix are
!   checked.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SymLargestEigenVal
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 10
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
REAL(DFP) :: lam(n)
!! exact eigenvalues, ascending
INTEGER(I4B) :: kk

DO kk = 1, n
  lam(kk) = 2.0_DFP - 2.0_DFP * COS(kk * Pi / (n + 1))
END DO

! Test 1: largest eigenvalue, default which = "LA" (SymLargestEigenVal1)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans

  CALL InitiateLaplace(mat, shift=0.0_DFP)
  ans = SymLargestEigenVal(mat)
  CALL OK(ABS(ans - lam(n)) .LT. tol, "largest eigenvalue, which = LA")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: which = "LM" picks the eigenvalue of largest magnitude
! The matrix A - 3 I has eigenvalues lam - 3 in (-3, 1); the one of
! largest magnitude is lam(1) - 3, the algebraic largest is lam(n) - 3.
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans

  CALL InitiateLaplace(mat, shift=3.0_DFP)
  ans = SymLargestEigenVal(mat, which="LM")
  CALL OK(ABS(ans - (lam(1) - 3.0_DFP)) .LT. tol, &
          "shifted matrix, which = LM")
  ans = SymLargestEigenVal(mat, which="LA")
  CALL OK(ABS(ans - (lam(n) - 3.0_DFP)) .LT. tol, &
          "shifted matrix, which = LA")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 3: three largest eigenvalues (SymLargestEigenVal2)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans(3)

  CALL InitiateLaplace(mat, shift=0.0_DFP)
  ans = SymLargestEigenVal(mat, nev=3)
  CALL OK(HasValue(ans, lam(n)) .AND. HasValue(ans, lam(n - 1)) &
          .AND. HasValue(ans, lam(n - 2)), "three largest eigenvalues")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 4: user given ncv, maxIter and tol (SymLargestEigenVal2)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans(2)

  CALL InitiateLaplace(mat, shift=0.0_DFP)
  ans = SymLargestEigenVal(mat, nev=2, which="LA", ncv=6, &
                           maxIter=500, tol=1.0E-12_DFP)
  CALL OK(HasValue(ans, lam(n)) .AND. HasValue(ans, lam(n - 1)), &
          "two largest eigenvalues, ncv = 6")
  CALL DEALLOCATE(mat)
END BLOCK

CONTAINS

! CSR matrix of tridiag(-1, 2 - shift, -1), size n
SUBROUTINE InitiateLaplace(mat, shift)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat
  REAL(DFP), INTENT(IN) :: shift

  REAL(DFP) :: A(3 * n)
  INTEGER(I4B) :: IA(n + 1), JA(3 * n), ii, nnz

  nnz = 0
  IA(1) = 1
  DO ii = 1, n
    IF (ii .GT. 1) THEN
      nnz = nnz + 1
      A(nnz) = -1.0_DFP
      JA(nnz) = ii - 1
    END IF
    nnz = nnz + 1
    A(nnz) = 2.0_DFP - shift
    JA(nnz) = ii
    IF (ii .LT. n) THEN
      nnz = nnz + 1
      A(nnz) = -1.0_DFP
      JA(nnz) = ii + 1
    END IF
    IA(ii + 1) = nnz + 1
  END DO
  CALL Initiate(obj=mat, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE InitiateLaplace

! True if val is one of the entries of vals (within tol)
FUNCTION HasValue(vals, val) RESULT(ans)
  REAL(DFP), INTENT(IN) :: vals(:)
  REAL(DFP), INTENT(IN) :: val
  LOGICAL(LGT) :: ans

  ans = ANY(ABS(vals - val) .LT. tol)
END FUNCTION HasValue

END PROGRAM main
