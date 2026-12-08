!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: SymSmallestEigenVal factors the current values of the matrix
!
! Description:
!   Regression test for easifem/base#703. The matrix is the 1D Laplacian
!   tridiag(-1, 2, -1) of size n = 10, with eigenvalues
!   2 - 2 cos(k pi / (n + 1)), k = 1, ..., n.
!   LinSolve factors the matrix first. Then the values are scaled by 2,
!   so the eigenvalues are doubled. SymSmallestEigenVal must return the
!   eigenvalues of the scaled matrix, not those of the stored factors.
!   The last test frees the factors in LinSolve (isFreeFactors) before
!   the eigenvalue call. The library must be built with SuperLU.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: LinSolve
USE CSRMatrix_Method, ONLY: SymSmallestEigenVal
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 10
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
REAL(DFP) :: lam(n)
!! exact eigenvalues of the unscaled matrix, ascending
REAL(DFP) :: x(n), b(n)
INTEGER(I4B) :: kk

DO kk = 1, n
  lam(kk) = 2.0_DFP - 2.0_DFP * COS(kk * Pi / (n + 1))
END DO
b = 1.0_DFP

! Test 1: LinSolve, scale the values, smallest eigenvalue
! (SymSmallestEigenVal1)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans

  CALL InitiateLaplace(mat)
  CALL LinSolve(x=x, a=mat, b=b)
  mat%A = 2.0_DFP * mat%A
  ans = SymSmallestEigenVal(mat)
  CALL OK(ABS(ans - 2.0_DFP * lam(1)) .LT. tol, &
          "smallest eigenvalue after the values change")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: two calls, the values change between them
! (SymSmallestEigenVal1)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans1, ans2

  CALL InitiateLaplace(mat)
  ans1 = SymSmallestEigenVal(mat)
  mat%A = 2.0_DFP * mat%A
  ans2 = SymSmallestEigenVal(mat)
  CALL OK(ABS(ans1 - lam(1)) .LT. tol &
          .AND. ABS(ans2 - 2.0_DFP * lam(1)) .LT. tol, &
          "second call sees the new values")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 3: LinSolve, scale the values, two smallest eigenvalues
! (SymSmallestEigenVal2)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans(2)

  CALL InitiateLaplace(mat)
  CALL LinSolve(x=x, a=mat, b=b)
  mat%A = 2.0_DFP * mat%A
  ans = SymSmallestEigenVal(mat, nev=2)
  CALL OK(HasValue(ans, 2.0_DFP * lam(1)) &
          .AND. HasValue(ans, 2.0_DFP * lam(2)), &
          "two smallest eigenvalues after the values change")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 4: LinSolve frees the factors, then smallest eigenvalue
! (SymSmallestEigenVal1)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans

  CALL InitiateLaplace(mat)
  CALL LinSolve(x=x, a=mat, b=b, isFreeFactors=.TRUE.)
  ans = SymSmallestEigenVal(mat)
  CALL OK(ABS(ans - lam(1)) .LT. tol, &
          "smallest eigenvalue after the factors are freed")
  CALL DEALLOCATE(mat)
END BLOCK

CONTAINS

! CSR matrix of tridiag(-1, 2, -1), size n
SUBROUTINE InitiateLaplace(mat)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat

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
    A(nnz) = 2.0_DFP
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
