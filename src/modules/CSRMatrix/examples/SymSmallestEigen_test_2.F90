!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: SymSmallestEigen of a generalized problem
!
! Description:
!   Linear finite elements for a bar with fixed ends, element length 1:
!   mat = tridiag(-1, 2, -1) and massMat = tridiag(1, 4, 1) / 6. With
!   t = k pi / (n + 1), the eigenvalues are
!   (2 - 2 cos t) / ((4 + 2 cos t) / 6).
!   With free ends, mat is singular and needs a negative shift. Then
!   t = (k - 1) pi / (n - 1), and the first eigenvalue is 0.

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
TYPE(CSRMatrix_) :: mat, massMat
REAL(DFP) :: lam(n), val(nev), vec(n, nev), theta
INTEGER(I4B) :: kk, info

! exact eigenvalues, ascending
DO kk = 1, n
  theta = kk * Pi / (n + 1)
  lam(kk) = (2.0_DFP - 2.0_DFP * COS(theta)) / &
            ((4.0_DFP + 2.0_DFP * COS(theta)) / 6.0_DFP)
END DO
CALL InitiateTridiag(mat, 2.0_DFP, -1.0_DFP, .FALSE.)
CALL InitiateTridiag(massMat, 4.0_DFP / 6.0_DFP, 1.0_DFP / 6.0_DFP, &
                     .FALSE.)


CALL SymSmallestEigen(mat, massMat, val, vec, info=info)
CALL OK(info .EQ. 0, "info = 0")
CALL OK(MAXVAL(ABS(val - lam(1:nev))) .LT. tol, &
        "smallest eigenvalues, ascending")
CALL OK(Residual(mat, massMat, val, vec) .LT. tol, "K x = lambda M x")
CALL OK(OrthoError(massMat, vec) .LT. tol, "x^T M x = 1, M-orthogonal")

! sigma inside the spectrum
CALL SymSmallestEigen(mat, massMat, val, vec, which="SM", &
                      sigma=0.5_DFP * (lam(20) + lam(21)), info=info)
CALL OK(info .EQ. 0 .AND. MAXVAL(ABS(val - lam(19:22))) .LT. tol, &
        "SM: eigenvalues closest to sigma")
CALL OK(Residual(mat, massMat, val, vec) .LT. tol, &
        "K x = lambda M x with sigma")
CALL OK(OrthoError(massMat, vec) .LT. tol, "M-orthogonal with sigma")

! without eigenvectors
CALL SymSmallestEigen(mat, massMat, val, info=info)
CALL OK(info .EQ. 0 .AND. MAXVAL(ABS(val - lam(1:nev))) .LT. tol, &
        "values only")

! free ends
CALL DEALLOCATE (mat)
CALL DEALLOCATE (massMat)
CALL InitiateTridiag(mat, 2.0_DFP, -1.0_DFP, .TRUE.)
CALL InitiateTridiag(massMat, 4.0_DFP / 6.0_DFP, 1.0_DFP / 6.0_DFP, &
                     .TRUE.)
DO kk = 1, nev
  theta = (kk - 1) * Pi / (n - 1)
  lam(kk) = (2.0_DFP - 2.0_DFP * COS(theta)) / &
            ((4.0_DFP + 2.0_DFP * COS(theta)) / 6.0_DFP)
END DO
CALL SymSmallestEigen(mat, massMat, val, vec, sigma=-0.01_DFP, info=info)
CALL OK(info .EQ. 0 .AND. MAXVAL(ABS(val - lam(1:nev))) .LT. tol, &
        "free ends, singular K")
CALL OK(Residual(mat, massMat, val, vec) .LT. tol, &
        "free ends, K x = lambda M x")
CALL OK(MAXVAL(vec(:, 1)) - MINVAL(vec(:, 1)) .LT. tol, &
        "free ends, first mode is a rigid motion")

CALL DEALLOCATE (mat)
CALL DEALLOCATE (massMat)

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

! Largest entry of mat x - lambda massMat x over all pairs
FUNCTION Residual(mat, massMat, val, vec) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: mat, massMat
  REAL(DFP), INTENT(IN) :: val(:), vec(:, :)
  REAL(DFP) :: ans, y(n), z(n)
  INTEGER(I4B) :: ii

  ans = 0.0_DFP
  DO ii = 1, SIZE(val)
    CALL MatVec(obj=mat, x=vec(:, ii), y=y)
    CALL MatVec(obj=massMat, x=vec(:, ii), y=z)
    ans = MAX(ans, MAXVAL(ABS(y - val(ii) * z)))
  END DO
END FUNCTION Residual

! Largest entry of vec^T massMat vec - I
FUNCTION OrthoError(massMat, vec) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: massMat
  REAL(DFP), INTENT(IN) :: vec(:, :)
  REAL(DFP) :: ans, gram(SIZE(vec, 2)), y(n)
  INTEGER(I4B) :: ii

  ans = 0.0_DFP
  DO ii = 1, SIZE(vec, 2)
    CALL MatVec(obj=massMat, x=vec(:, ii), y=y)
    gram = MATMUL(y, vec)
    gram(ii) = gram(ii) - 1.0_DFP
    ans = MAX(ans, MAXVAL(ABS(gram)))
  END DO
END FUNCTION OrthoError

END PROGRAM main
