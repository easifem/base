!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: SymLargestEigen of a symmetric matrix
!
! Description:
!   The matrix is the 1D Laplacian tridiag(-1, 2, -1) of size n. Its
!   eigenvalues are 2 - 2 cos(k pi / (n + 1)), and the entries of the
!   eigenvectors are sin(k i pi / (n + 1)).

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: MatVec
USE CSRMatrix_Method, ONLY: SymLargestEigen
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 50, nev = 4
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
TYPE(CSRMatrix_) :: mat
REAL(DFP) :: lam(n), val(nev), vec(n, nev), exact(n)
INTEGER(I4B) :: ii, jj, kk, info
LOGICAL(LGT) :: isok

! exact eigenvalues, ascending
DO kk = 1, n
  lam(kk) = 2.0_DFP - 2.0_DFP * COS(kk * Pi / (n + 1))
END DO
CALL InitiateTridiag(mat, 2.0_DFP, -1.0_DFP, .FALSE.)


CALL SymLargestEigen(mat, val, vec, info=info)
CALL OK(info .EQ. 0, "info = 0")
CALL OK(MAXVAL(ABS(val - lam(n - nev + 1:n))) .LT. tol, &
        "largest eigenvalues, ascending")
CALL OK(Residual(mat, val, vec) .LT. tol, "A x = lambda x")
CALL OK(OrthoError(vec) .LT. tol, "orthonormal eigenvectors")
isok = .TRUE.
DO ii = 1, nev
  kk = n - nev + ii
  exact = [(SIN(kk * jj * Pi / (n + 1)), jj=1, n)]
  exact = exact / NORM2(exact)
  isok = isok .AND. ABS(ABS(DOT_PRODUCT(exact, vec(:, ii))) - 1.0_DFP) &
         .LT. tol
END DO
CALL OK(isok, "exact eigenvectors")

! without eigenvectors
CALL SymLargestEigen(mat, val, which="LM", info=info)
CALL OK(info .EQ. 0 .AND. &
        MAXVAL(ABS(val - lam(n - nev + 1:n))) .LT. tol, &
        "values only, which = LM")

! one iteration is not enough: the pairs that did not converge are 0
CALL SymLargestEigen(mat, val, vec, NCV=nev + 1, maxIter=1, info=info)
CALL OK(info .GT. 0 .AND. info .LE. nev, "not converged, info > 0")
CALL OK(ALL(val(nev - info + 1:) .EQ. 0.0_DFP) .AND. &
        ALL(vec(:, nev - info + 1:) .EQ. 0.0_DFP), &
        "pairs that did not converge are 0")

! errors
CALL SymLargestEigen(mat, val, vec(1:n - 1, :), info=info)
CALL OK(info .EQ. -300, "wrong shape of eigenVec")
CALL SymLargestEigen(mat, val, vec, NCV=nev, info=info)
CALL OK(info .EQ. -3 .AND. ALL(vec .EQ. 0.0_DFP), "wrong NCV")

CALL DEALLOCATE (mat)

CONTAINS

! CSR matrix of tridiag(offDiag, diag, offDiag), size n. If isFree, the
! first and last diagonal entries are diag / 2 (free ends).
SUBROUTINE InitiateTridiag(mat, diag, offDiag, isFree)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat
  REAL(DFP), INTENT(IN) :: diag, offDiag
  LOGICAL(LGT), INTENT(IN) :: isFree

  REAL(DFP) :: A(3 * n)
  INTEGER(I4B) :: IA(n + 1), JA(3 * n), ii, jj, nnz

  nnz = 0
  IA(1) = 1
  DO ii = 1, n
    DO jj = MAX(ii - 1, 1), MIN(ii + 1, n)
      nnz = nnz + 1
      JA(nnz) = jj
      A(nnz) = offDiag
      IF (ii .EQ. jj) A(nnz) = diag
    END DO
    IA(ii + 1) = nnz + 1
  END DO
  IF (isFree) THEN
    A(1) = 0.5_DFP * diag
    A(nnz) = 0.5_DFP * diag
  END IF
  CALL Initiate(obj=mat, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE InitiateTridiag

! Largest entry of mat x - lambda x over all pairs
FUNCTION Residual(mat, val, vec) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: mat
  REAL(DFP), INTENT(IN) :: val(:), vec(:, :)
  REAL(DFP) :: ans, y(n)
  INTEGER(I4B) :: ii

  ans = 0.0_DFP
  DO ii = 1, SIZE(val)
    CALL MatVec(obj=mat, x=vec(:, ii), y=y)
    ans = MAX(ans, MAXVAL(ABS(y - val(ii) * vec(:, ii))))
  END DO
END FUNCTION Residual

! Largest entry of vec^T vec - I
FUNCTION OrthoError(vec) RESULT(ans)
  REAL(DFP), INTENT(IN) :: vec(:, :)
  REAL(DFP) :: ans, gram(SIZE(vec, 2), SIZE(vec, 2))
  INTEGER(I4B) :: ii

  gram = MATMUL(TRANSPOSE(vec), vec)
  DO ii = 1, SIZE(vec, 2)
    gram(ii, ii) = gram(ii, ii) - 1.0_DFP
  END DO
  ans = MAXVAL(ABS(gram))
END FUNCTION OrthoError

END PROGRAM main
