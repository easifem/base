!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: SymSchurLargestEigenVal, largest eigenvalues of a Schur complement
!
! Description:
!   S = transpose(B) inv(A) B is the Schur complement of a symmetric A.
!   A = diag(1, 2, -4, 5, 8, 10) is 6 x 6 and B is 6 x 5 with
!   B(i, i) = [1, 2, 6, 5, 6], so S = diag(1, 2, -9, 5, 4.5). The
!   routine uses the stored SuperLU factors of A, so A is factored first
!   with one call to LinSolve.
!
!   - Test 1: one eigenvalue, which = "LA" (default) gives 5.
!   - Test 2: one eigenvalue, which = "LM" gives -9.
!   - Test 3: one eigenvalue with NCV, maxIter and tol given.
!   - Test 4: two eigenvalues, which = "LA" gives 4.5 and 5.
!   - Test 5: two eigenvalues, which = "LM" gives -9 and 5.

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

INTEGER(I4B), PARAMETER :: n = 6, m = 5
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
REAL(DFP), PARAMETER :: aDiag(n) = REAL([1, 2, -4, 5, 8, 10], DFP)
!! diagonal of A
REAL(DFP), PARAMETER :: bDiag(m) = REAL([1, 2, 6, 5, 6], DFP)
!! B(i, i), the other entries of B are zero

TYPE(CSRMatrix_) :: matA, matB

CALL InitiateDiag(matA, aDiag, n, n)
CALL InitiateDiag(matB, bDiag, n, m)
CALL Factor(matA)

! Test 1: one eigenvalue, algebraic largest (default)
BLOCK
  REAL(DFP) :: ans

  ans = SymSchurLargestEigenVal(A=matA, B=matB)
  CALL OK(ABS(ans - 5.0_DFP) .LT. tol, &
          "SymSchurLargestEigenVal: which = LA (default)")
END BLOCK

! Test 2: one eigenvalue, largest magnitude
BLOCK
  REAL(DFP) :: ans

  ans = SymSchurLargestEigenVal(A=matA, B=matB, which="LM")
  CALL OK(ABS(ans + 9.0_DFP) .LT. tol, &
          "SymSchurLargestEigenVal: which = LM")
END BLOCK

! Test 3: one eigenvalue, NCV, maxIter and tol given
BLOCK
  REAL(DFP) :: ans

  ans = SymSchurLargestEigenVal(A=matA, B=matB, which="LA", NCV=4, &
                                maxIter=100, tol=1.0E-12_DFP)
  CALL OK(ABS(ans - 5.0_DFP) .LT. tol, &
          "SymSchurLargestEigenVal: NCV, maxIter, tol")
END BLOCK

! Test 4: two eigenvalues, algebraic largest
BLOCK
  REAL(DFP) :: ans(2)

  ans = SymSchurLargestEigenVal(A=matA, B=matB, nev=2)
  CALL OK(ABS(MINVAL(ans) - 4.5_DFP) .LT. tol .AND. &
          ABS(MAXVAL(ans) - 5.0_DFP) .LT. tol, &
          "SymSchurLargestEigenVal: nev = 2, which = LA (default)")
END BLOCK

! Test 5: two eigenvalues, largest magnitude
BLOCK
  REAL(DFP) :: ans(2)

  ans = SymSchurLargestEigenVal(A=matA, B=matB, nev=2, which="LM")
  CALL OK(ABS(MINVAL(ans) + 9.0_DFP) .LT. tol .AND. &
          ABS(MAXVAL(ans) - 5.0_DFP) .LT. tol, &
          "SymSchurLargestEigenVal: nev = 2, which = LM")
END BLOCK

CALL DEALLOCATE(matA)
CALL DEALLOCATE(matB)

CONTAINS

! Factor A with SuperLU, so that the Schur products can use the factors
SUBROUTINE Factor(mat)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat

  REAL(DFP) :: b(SIZE(mat%csr%IA) - 1)
  INTEGER(I4B) :: info

  b = 1.0_DFP
  CALL LinSolve(A=mat, B=b, isFactored=.FALSE._LGT, info=info)
  CALL OK(info .EQ. 0, "LinSolve: A is factored")
END SUBROUTINE Factor

! nrow x ncol CSR matrix with mat(i, i) = d(i), other entries zero
SUBROUTINE InitiateDiag(mat, d, nrow, ncol)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat
  REAL(DFP), INTENT(IN) :: d(:)
  INTEGER(I4B), INTENT(IN) :: nrow
  INTEGER(I4B), INTENT(IN) :: ncol

  INTEGER(I4B) :: IA(nrow + 1), JA(SIZE(d)), ii

  IA(1) = 1
  DO ii = 1, nrow
    IA(ii + 1) = IA(ii)
    IF (ii .LE. SIZE(d)) IA(ii + 1) = IA(ii) + 1
  END DO
  JA = [(ii, ii=1, SIZE(d))]
  CALL Initiate(obj=mat, A=d, IA=IA, JA=JA, ncol=ncol)
END SUBROUTINE InitiateDiag

END PROGRAM main
