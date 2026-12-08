!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: SymSmallestEigenVal returns info and never stops
!
! Description:
!   Regression test for easifem/base#996. On a dsaupd error the old
!   SymSmallestEigenVal1 returned 0 and SymSmallestEigenVal2 stopped
!   the program. On a dseupd error it was the other way round. There
!   was no info argument and the messages went to stdout. Now both
!   return zeros, set info and write the messages to stderr.
!
!   The matrix is the 1D Laplacian tridiag(-1, 2, -1) of size n = 20.
!   Its eigenvalues are 2 - 2 cos(k pi / (n + 1)), k = 1, ..., n.
!   SymSmallestEigenVal needs SuperLU.
!
!   - Test 1: success, info = 0 and the smallest eigenvalue.
!   - Test 2: nev = 2, success, info = 0.
!   - Test 3: maxIter = 0, dsaupd error -4, zero returned.
!   - Test 4: nev = 2, maxIter = 0, dsaupd error -4, zeros returned.
!     The old code stopped the program here.
!   - Test 5: NCV = 1 is not valid, info = -3.
!   - Test 6: which = "LA" is not valid, info = -5.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SymSmallestEigenVal
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 20
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
REAL(DFP) :: lam(n)
!! exact eigenvalues, ascending
INTEGER(I4B) :: kk

DO kk = 1, n
  lam(kk) = 2.0_DFP - 2.0_DFP * COS(kk * Pi / (n + 1))
END DO

! Test 1: success
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans
  INTEGER(I4B) :: info

  CALL InitiateLaplace(mat)
  ans = SymSmallestEigenVal(mat, info=info)
  CALL OK(info .EQ. 0 .AND. ABS(ans - lam(1)) .LT. tol, &
          "success: info = 0, smallest eigenvalue")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: success with nev = 2
BLOCK
  INTEGER(I4B), PARAMETER :: nev = 2
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans(nev)
  INTEGER(I4B) :: info

  CALL InitiateLaplace(mat)
  ans = SymSmallestEigenVal(mat, nev=nev, info=info)
  CALL OK(info .EQ. 0 .AND. ANY(ABS(ans - lam(1)) .LT. tol) .AND. &
          ANY(ABS(ans - lam(2)) .LT. tol), &
          "nev = 2: info = 0, 2 smallest eigenvalues")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 3: dsaupd error, single value
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans
  INTEGER(I4B) :: info

  CALL InitiateLaplace(mat)
  ans = SymSmallestEigenVal(mat, maxIter=0, info=info)
  CALL OK(info .EQ. -4 .AND. ans .EQ. 0.0_DFP, &
          "maxIter = 0: info = -4, zero")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 4: dsaupd error, nev values, the old code stopped
BLOCK
  INTEGER(I4B), PARAMETER :: nev = 2
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans(nev)
  INTEGER(I4B) :: info

  CALL InitiateLaplace(mat)
  ans = SymSmallestEigenVal(mat, nev=nev, maxIter=0, info=info)
  CALL OK(info .EQ. -4 .AND. ALL(ans .EQ. 0.0_DFP), &
          "nev = 2, maxIter = 0: info = -4, zeros, no stop")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 5: NCV not valid
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans
  INTEGER(I4B) :: info

  CALL InitiateLaplace(mat)
  ans = SymSmallestEigenVal(mat, ncv=1, info=info)
  CALL OK(info .EQ. -3 .AND. ans .EQ. 0.0_DFP, &
          "NCV = 1: info = -3, zero")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 6: which not valid
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans
  INTEGER(I4B) :: info

  CALL InitiateLaplace(mat)
  ans = SymSmallestEigenVal(mat, which="LA", info=info)
  CALL OK(info .EQ. -5 .AND. ans .EQ. 0.0_DFP, &
          "which = LA: info = -5, zero")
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

END PROGRAM main
