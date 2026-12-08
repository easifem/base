!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: SymSmallestEigenVal with nev >= 20 and the default NCV
!
! Description:
!   Regression test for easifem/base#994. The default NCV of
!   SymSmallestEigenVal2 was MIN(n, 20), so nev = 25 gave an ARPACK
!   error and the program stopped. Now the default is
!   MIN(n, MAX(2 * nev + 1, 20)).
!
!   The matrix is the 1D Laplacian tridiag(-1, 2, -1) of size n = 100.
!   Its eigenvalues are 2 - 2 cos(k pi / (n + 1)), k = 1, ..., n.
!   SymSmallestEigenVal needs SuperLU.
!
!   - Test 1: nev = 25, the 25 smallest eigenvalues are returned.
!   - Test 2: nev = n is not valid. The function prints an error and
!     returns zeros. The old code stopped the program.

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

INTEGER(I4B), PARAMETER :: n = 100
INTEGER(I4B), PARAMETER :: nev = 25
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
REAL(DFP) :: lam(n)
!! exact eigenvalues, ascending
INTEGER(I4B) :: kk

DO kk = 1, n
  lam(kk) = 2.0_DFP - 2.0_DFP * COS(kk * Pi / (n + 1))
END DO

! Test 1: 25 smallest eigenvalues with the default NCV
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans(nev)
  LOGICAL(LGT) :: isFound

  CALL InitiateLaplace(mat)
  ans = SymSmallestEigenVal(mat, nev=nev)

  isFound = .TRUE.
  DO kk = 1, nev
    IF (.NOT. HasValue(ans, lam(kk))) isFound = .FALSE.
  END DO
  CALL OK(isFound, "nev = 25: the 25 smallest eigenvalues")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: nev = n is not valid, zeros are returned
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans(n)

  CALL InitiateLaplace(mat)
  ans = SymSmallestEigenVal(mat, nev=n)
  CALL OK(ALL(ans .EQ. 0.0_DFP), "nev = n: zeros, no stop")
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
