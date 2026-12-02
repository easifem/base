!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: NestedDissect, fill-reducing ordering of a CSR matrix with Metis
!
! Description:
!   NestedDissect needs easifemBase built with USE_METIS.
!   The matrix is the 5-point Laplacian on a 4 x 4 grid of nodes.
!   The test checks the name of the ordering, the sizes of PERM and
!   IPERM, that PERM is a permutation of 1, ..., n, and that IPERM is
!   the inverse of PERM. The permuted matrix A'(i, j) = A(PERM(i),
!   PERM(j)) must keep the nonzero count and the symmetry of A.
!   The same reorder object is then reused for a smaller matrix, a
!   tridiagonal matrix of size 5.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: SparseMatrixReOrdering_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: NestedDissect
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nx = 4
INTEGER(I4B), PARAMETER :: n = nx * nx
INTEGER(I4B), PARAMETER :: m = 5
TYPE(SparseMatrixReOrdering_) :: reorder
REAL(DFP) :: Ad(n, n), Bd(m, m)

Ad = Laplacian2D(nx)
Bd = Tridiagonal(m)

! Test 1: name, sizes and permutation property on a 4 x 4 grid
BLOCK
  TYPE(CSRMatrix_) :: mat

  CALL InitiateCSR(mat, Ad)
  CALL NestedDissect(reorder=reorder, csrMat=mat)

  CALL OK(TRIM(reorder%name) .EQ. "NodeND", "grid: name is NodeND")
  CALL OK(SIZE(reorder%PERM) .EQ. n, "grid: SIZE(PERM) = n")
  CALL OK(SIZE(reorder%IPERM) .EQ. n, "grid: SIZE(IPERM) = n")
  CALL OK(IsPermutation(reorder%PERM), "grid: PERM is a permutation")
  CALL OK(IsInverse(reorder%PERM, reorder%IPERM), &
          "grid: IPERM is the inverse of PERM")

  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: the permuted matrix keeps the nonzero count and the symmetry
BLOCK
  REAL(DFP) :: Pd(n, n)

  Pd = Ad(reorder%PERM, reorder%PERM)
  CALL OK(COUNT(Pd .NE. 0.0_DFP) .EQ. COUNT(Ad .NE. 0.0_DFP), &
          "grid: permuted matrix keeps the nonzero count")
  CALL OK(ALL(Pd .EQ. TRANSPOSE(Pd)), &
          "grid: permuted matrix is symmetric")
END BLOCK

! Test 3: the same reorder object is reused for a smaller matrix
BLOCK
  TYPE(CSRMatrix_) :: mat

  CALL InitiateCSR(mat, Bd)
  CALL NestedDissect(reorder=reorder, csrMat=mat)

  CALL OK(SIZE(reorder%PERM) .EQ. m, "reuse: SIZE(PERM) = m")
  CALL OK(SIZE(reorder%IPERM) .EQ. m, "reuse: SIZE(IPERM) = m")
  CALL OK(IsPermutation(reorder%PERM), "reuse: PERM is a permutation")
  CALL OK(IsInverse(reorder%PERM, reorder%IPERM), &
          "reuse: IPERM is the inverse of PERM")

  CALL DEALLOCATE(mat)
END BLOCK

CONTAINS

! 5-point Laplacian on an nx x nx grid of nodes
FUNCTION Laplacian2D(k) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: k
  REAL(DFP) :: ans(k * k, k * k)

  INTEGER(I4B) :: ii, jj, kk

  ans = 0.0_DFP
  DO jj = 1, k
    DO ii = 1, k
      kk = ii + (jj - 1) * k
      ans(kk, kk) = 4.0_DFP
      IF (ii .GT. 1) ans(kk, kk - 1) = -1.0_DFP
      IF (ii .LT. k) ans(kk, kk + 1) = -1.0_DFP
      IF (jj .GT. 1) ans(kk, kk - k) = -1.0_DFP
      IF (jj .LT. k) ans(kk, kk + k) = -1.0_DFP
    END DO
  END DO
END FUNCTION Laplacian2D

! Tridiagonal matrix with 2 on the diagonal and -1 next to it
FUNCTION Tridiagonal(k) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: k
  REAL(DFP) :: ans(k, k)

  INTEGER(I4B) :: ii

  ans = 0.0_DFP
  DO ii = 1, k
    ans(ii, ii) = 2.0_DFP
    IF (ii .GT. 1) ans(ii, ii - 1) = -1.0_DFP
    IF (ii .LT. k) ans(ii, ii + 1) = -1.0_DFP
  END DO
END FUNCTION Tridiagonal

! True if perm contains each of 1, ..., SIZE(perm) once
FUNCTION IsPermutation(perm) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: perm(:)
  LOGICAL(LGT) :: ans

  LOGICAL(LGT) :: seen(SIZE(perm))
  INTEGER(I4B) :: ii

  ans = .FALSE.
  seen = .FALSE.
  DO ii = 1, SIZE(perm)
    IF (perm(ii) .LT. 1 .OR. perm(ii) .GT. SIZE(perm)) RETURN
    IF (seen(perm(ii))) RETURN
    seen(perm(ii)) = .TRUE.
  END DO
  ans = .TRUE.
END FUNCTION IsPermutation

! True if iperm(perm(i)) = i for all i
FUNCTION IsInverse(perm, iperm) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: perm(:)
  INTEGER(I4B), INTENT(IN) :: iperm(:)
  LOGICAL(LGT) :: ans

  INTEGER(I4B) :: ii

  ans = .FALSE.
  IF (.NOT. IsPermutation(iperm)) RETURN
  DO ii = 1, SIZE(perm)
    IF (iperm(perm(ii)) .NE. ii) RETURN
  END DO
  ans = .TRUE.
END FUNCTION IsInverse

! CSR matrix with the nonzero entries of a dense matrix
SUBROUTINE InitiateCSR(mat, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat
  REAL(DFP), INTENT(IN) :: dense(:, :)

  REAL(DFP) :: A(SIZE(dense))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(SIZE(dense)), ii, jj, nnz

  nnz = 0
  IA(1) = 1
  DO ii = 1, SIZE(dense, 1)
    DO jj = 1, SIZE(dense, 2)
      IF (dense(ii, jj) .NE. 0.0_DFP) THEN
        nnz = nnz + 1
        A(nnz) = dense(ii, jj)
        JA(nnz) = jj
      END IF
    END DO
    IA(ii + 1) = nnz + 1
  END DO
  CALL Initiate(obj=mat, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE InitiateCSR

END PROGRAM main
