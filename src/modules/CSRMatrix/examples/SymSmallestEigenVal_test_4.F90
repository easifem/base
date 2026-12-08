!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: SymSmallestEigenVal accepts only which = "SA" or "SM"
!
! Description:
!   Regression test for easifem/base#995. The old code built the ARPACK
!   which as "L"//which(2:2). So which = "LA" gave the same as "SA",
!   which = "sa" gave the ARPACK which "La" (an ARPACK error), and a
!   one-character which read which(2:2) out of range. Now only "SA" and
!   "SM" are valid, in any case. Other values print an error to stderr
!   and give zeros.
!
!   The matrix is tridiag(-1, d, -1) of size n = 10. Its eigenvalues
!   are d - 2 cos(k pi / (n + 1)), k = 1, ..., n.
!   SymSmallestEigenVal needs SuperLU.
!
!   - Test 1: which = "sa" (lower case), d = 2: smallest eigenvalue.
!   - Test 2: which = "LA" is not valid: zero is returned.
!   - Test 3: which = "S" is not valid: zeros are returned.
!   - Test 4: d = -1 (indefinite). "SA" gives the smallest positive
!     eigenvalue, not the algebraically smallest one.
!   - Test 5: d = -1 (indefinite). "SM" gives the eigenvalue closest
!     to zero.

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

INTEGER(I4B), PARAMETER :: n = 10
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
REAL(DFP) :: lam(n)
!! exact eigenvalues of tridiag(-1, 0, -1), ascending
INTEGER(I4B) :: kk

DO kk = 1, n
  lam(kk) = -2.0_DFP * COS(kk * Pi / (n + 1))
END DO

! Test 1: lower-case which is accepted
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans

  CALL InitiateTridiag(mat, d=2.0_DFP)
  ans = SymSmallestEigenVal(mat, which="sa")
  CALL OK(ABS(ans - (2.0_DFP + lam(1))) .LT. tol, &
          "which = sa: smallest eigenvalue")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: which = "LA" is not valid
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans

  CALL InitiateTridiag(mat, d=2.0_DFP)
  ans = SymSmallestEigenVal(mat, which="LA")
  CALL OK(ans .EQ. 0.0_DFP, "which = LA: zero, not valid")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 3: one-character which is not valid
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans(2)

  CALL InitiateTridiag(mat, d=2.0_DFP)
  ans = SymSmallestEigenVal(mat, nev=2, which="S")
  CALL OK(ALL(ans .EQ. 0.0_DFP), "which = S: zeros, not valid")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 4: indefinite matrix, SA gives the smallest positive eigenvalue
! eigenvalues are -1 + lam(k); the smallest positive is k = 8
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans

  CALL InitiateTridiag(mat, d=-1.0_DFP)
  ans = SymSmallestEigenVal(mat, which="SA")
  CALL OK(ABS(ans - (-1.0_DFP + lam(8))) .LT. tol, &
          "indefinite, which = SA: smallest positive eigenvalue")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 5: indefinite matrix, SM gives the eigenvalue closest to zero
! the closest to zero is k = 7 (negative)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: ans

  CALL InitiateTridiag(mat, d=-1.0_DFP)
  ans = SymSmallestEigenVal(mat, which="SM")
  CALL OK(ABS(ans - (-1.0_DFP + lam(7))) .LT. tol, &
          "indefinite, which = SM: eigenvalue closest to zero")
  CALL DEALLOCATE(mat)
END BLOCK

CONTAINS

! CSR matrix of tridiag(-1, d, -1), size n
SUBROUTINE InitiateTridiag(mat, d)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat
  REAL(DFP), INTENT(IN) :: d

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
    A(nnz) = d
    JA(nnz) = ii
    IF (ii .LT. n) THEN
      nnz = nnz + 1
      A(nnz) = -1.0_DFP
      JA(nnz) = ii + 1
    END IF
    IA(ii + 1) = nnz + 1
  END DO
  CALL Initiate(obj=mat, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE InitiateTridiag

END PROGRAM main
