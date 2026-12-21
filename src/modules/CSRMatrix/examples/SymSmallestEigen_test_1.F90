!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: SymSmallestEigen of a symmetric matrix
!
! Description:
!   The matrix is the 1D Laplacian tridiag(-1, 2, -1) of size n. Its
!   eigenvalues are 2 - 2 cos(k pi / (n + 1)), and the entries of the
!   eigenvectors are sin(k i pi / (n + 1)).
!   With a shift, the routine finds eigenvalues inside the spectrum.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: MatVec
USE CSRMatrix_Method, ONLY: SymSmallestEigen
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


CALL SymSmallestEigen(mat, val, vec, info=info)
CALL OK(info .EQ. 0, "info = 0")
CALL OK(MAXVAL(ABS(val - lam(1:nev))) .LT. tol, &
        "smallest eigenvalues, ascending")
CALL OK(Residual(mat, val, vec) .LT. tol, "A x = lambda x")
CALL OK(OrthoError(vec) .LT. tol, "orthonormal eigenvectors")
isok = .TRUE.
DO ii = 1, nev
  kk = ii
  exact = [(SIN(kk * jj * Pi / (n + 1)), jj=1, n)]
  exact = exact / NORM2(exact)
  isok = isok .AND. ABS(ABS(DOT_PRODUCT(exact, vec(:, ii))) - 1.0_DFP) &
         .LT. tol
END DO
CALL OK(isok, "exact eigenvectors")

! sigma between lam(20) and lam(21), nearer to lam(20)
CALL SymSmallestEigen(mat, val, vec, which="SA", &
                      sigma=0.6_DFP * lam(20) + 0.4_DFP * lam(21), &
                      info=info)
CALL OK(info .EQ. 0 .AND. MAXVAL(ABS(val - lam(21:24))) .LT. tol, &
        "SA: smallest eigenvalues above sigma")
CALL OK(Residual(mat, val, vec) .LT. tol, "A x = lambda x with sigma")

CALL SymSmallestEigen(mat, val, vec, which="SM", &
                      sigma=0.5_DFP * (lam(20) + lam(21)), info=info)
CALL OK(info .EQ. 0 .AND. MAXVAL(ABS(val - lam(19:22))) .LT. tol, &
        "SM: eigenvalues closest to sigma")
CALL OK(Residual(mat, val, vec) .LT. tol, "A x = lambda x with SM")

! mat is not changed by the shift
CALL SymSmallestEigen(mat, val, info=info)
CALL OK(info .EQ. 0 .AND. MAXVAL(ABS(val - lam(1:nev))) .LT. tol, &
        "values only, after a shift")

! errors
CALL SymSmallestEigen(mat, val, vec, which="LA", info=info)
CALL OK(info .EQ. -5 .AND. ALL(vec .EQ. 0.0_DFP), "wrong which")
CALL SymSmallestEigen(mat, val, vec(:, 1:nev - 1), info=info)
CALL OK(info .EQ. -300, "wrong shape of eigenVec")

! indefinite matrix tridiag(-1, 1, -1): eigenvalues are lam - 1
CALL DEALLOCATE (mat)
CALL InitiateTridiag(mat, 1.0_DFP, -1.0_DFP, .FALSE.)
CALL SymSmallestEigen(mat, val, vec, sigma=-1.5_DFP, info=info)
CALL OK(info .EQ. 0 .AND. &
        MAXVAL(ABS(val - lam(1:nev) + 1.0_DFP)) .LT. tol, &
        "negative eigenvalues with sigma below them")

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
