!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: SymSmallestEigenVal of a CSR matrix (Lanczos, shift-invert)
!
! Description:
!   The matrix is the 1D Laplacian tridiag(-1, 2, -1) of size n = 10.
!   Its eigenvalues are 2 - 2 cos(k pi / (n + 1)), k = 1, ..., n.
!   The smallest eigenvalue and the three smallest eigenvalues are
!   checked. SymSmallestEigenVal factors the matrix with SuperLU
!   (LinSolve), so the library must be built with SuperLU.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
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
!! exact eigenvalues, ascending
INTEGER(I4B) :: kk

DO kk = 1, n
  lam(kk) = 2.0_DFP - 2.0_DFP * COS(kk * Pi / (n + 1))
END DO

! Test 1: smallest eigenvalue, default which (SymSmallestEigenVal1)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans

  CALL InitiateLaplace(mat)
  ans = SymSmallestEigenVal(mat)
  CALL OK(ABS(ans - lam(1)) .LT. tol, "smallest eigenvalue")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: smallest eigenvalue, which = "SM" (SymSmallestEigenVal1)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans

  CALL InitiateLaplace(mat)
  ans = SymSmallestEigenVal(mat, which="SM")
  CALL OK(ABS(ans - lam(1)) .LT. tol, "smallest eigenvalue, which = SM")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 3: three smallest eigenvalues (SymSmallestEigenVal2)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans(3)

  CALL InitiateLaplace(mat)
  ans = SymSmallestEigenVal(mat, nev=3)
  CALL OK(HasValue(ans, lam(1)) .AND. HasValue(ans, lam(2)) &
          .AND. HasValue(ans, lam(3)), "three smallest eigenvalues")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 4: user given ncv, maxIter and tol (SymSmallestEigenVal2)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans(2)

  CALL InitiateLaplace(mat)
  ans = SymSmallestEigenVal(mat, nev=2, which="SA", ncv=6, &
                            maxIter=500, tol=1.0E-12_DFP)
  CALL OK(HasValue(ans, lam(1)) .AND. HasValue(ans, lam(2)), &
          "two smallest eigenvalues, ncv = 6")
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
