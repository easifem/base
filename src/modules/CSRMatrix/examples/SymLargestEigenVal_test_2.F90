!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: SymLargestEigenVal returns info and never stops
!
! Description:
!   Regression test for easifem/base#996. The old code had no info
!   argument, so the caller could not tell a failure from the
!   eigenvalue 0. After a dsaupd error it still called dseupd, and the
!   messages went to stdout. Now info gives the status, messages go to
!   stderr and dseupd is skipped after a dsaupd error.
!
!   The matrix is the 1D Laplacian tridiag(-1, 2, -1) of size n. Its
!   eigenvalues are 2 - 2 cos(k pi / (n + 1)), k = 1, ..., n.
!
!   - Test 1: success, info = 0 and the largest eigenvalue.
!   - Test 2: nev = 3, success, info = 0.
!   - Test 3: maxIter = 0, dsaupd error -4, zero returned.
!   - Test 4: nev = 2, maxIter = 0, dsaupd error -4, zeros returned.
!   - Test 5: NCV = 1 is not valid, info = -3.
!   - Test 6: nev = 5, maxIter = 1: no error. The values that did not
!     converge (info of them) are 0.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SymLargestEigenVal
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP

! Test 1: success
BLOCK
  INTEGER(I4B), PARAMETER :: n = 20
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans
  INTEGER(I4B) :: info

  CALL InitiateLaplace(mat, n)
  ans = SymLargestEigenVal(mat, info=info)
  CALL OK(info .EQ. 0 .AND. ABS(ans - LaplaceEig(n, n)) .LT. tol, &
          "success: info = 0, largest eigenvalue")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: success with nev = 3
BLOCK
  INTEGER(I4B), PARAMETER :: n = 20, nev = 3
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans(nev)
  INTEGER(I4B) :: info, kk
  LOGICAL :: isFound

  CALL InitiateLaplace(mat, n)
  ans = SymLargestEigenVal(mat, nev=nev, info=info)
  isFound = .TRUE.
  DO kk = n - nev + 1, n
    IF (.NOT. ANY(ABS(ans - LaplaceEig(kk, n)) .LT. tol)) THEN
      isFound = .FALSE.
    END IF
  END DO
  CALL OK(info .EQ. 0 .AND. isFound, &
          "nev = 3: info = 0, 3 largest eigenvalues")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 3: dsaupd error, single value
BLOCK
  INTEGER(I4B), PARAMETER :: n = 20
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans
  INTEGER(I4B) :: info

  CALL InitiateLaplace(mat, n)
  ans = SymLargestEigenVal(mat, maxIter=0, info=info)
  CALL OK(info .EQ. -4 .AND. ans .EQ. 0.0_DFP, &
          "maxIter = 0: info = -4, zero")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 4: dsaupd error, nev values
BLOCK
  INTEGER(I4B), PARAMETER :: n = 20, nev = 2
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans(nev)
  INTEGER(I4B) :: info

  CALL InitiateLaplace(mat, n)
  ans = SymLargestEigenVal(mat, nev=nev, maxIter=0, info=info)
  CALL OK(info .EQ. -4 .AND. ALL(ans .EQ. 0.0_DFP), &
          "nev = 2, maxIter = 0: info = -4, zeros")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 5: NCV not valid
BLOCK
  INTEGER(I4B), PARAMETER :: n = 20
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans
  INTEGER(I4B) :: info

  CALL InitiateLaplace(mat, n)
  ans = SymLargestEigenVal(mat, ncv=1, info=info)
  CALL OK(info .EQ. -3 .AND. ans .EQ. 0.0_DFP, &
          "NCV = 1: info = -3, zero")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 6: maxIter reached is not an error
BLOCK
  INTEGER(I4B), PARAMETER :: n = 200, nev = 5
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans(nev)
  INTEGER(I4B) :: info

  CALL InitiateLaplace(mat, n)
  ans = SymLargestEigenVal(mat, nev=nev, ncv=11, maxIter=1, info=info)
  CALL OK(info .GE. 0 .AND. info .LE. nev, &
          "maxIter = 1: info is 0, ..., nev")
  IF (info .GE. 0 .AND. info .LE. nev) THEN
    CALL OK(ALL(ans(nev - info + 1:nev) .EQ. 0.0_DFP), &
            "maxIter = 1: values that did not converge are 0")
  END IF
  CALL DEALLOCATE(mat)
END BLOCK

CONTAINS

! k-th eigenvalue of tridiag(-1, 2, -1) of size n
FUNCTION LaplaceEig(k, n) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: k
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: ans

  ans = 2.0_DFP - 2.0_DFP * COS(k * Pi / (n + 1))
END FUNCTION LaplaceEig

! CSR matrix of tridiag(-1, 2, -1), size n
SUBROUTINE InitiateLaplace(mat, n)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat
  INTEGER(I4B), INTENT(IN) :: n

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
