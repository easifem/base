!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: SetRow with row numbers (csrMat_setRow1, 1b, 3, 3b)
!
! Description:
!   A 4 by 4 tridiagonal matrix is stored in CSR format. One row or
!   several rows are set from a full row vector of size ncol, or from
!   one scalar. Only the stored entries of a row change: the entries
!   of the row vector at columns outside the sparsity pattern are not
!   used. The sparsity pattern does not change.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetRow
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: Ad(n, n) = RESHAPE(REAL([ &
                        1, 2, 0, 0, &
                        3, 4, 5, 0, &
                        0, 6, 7, 8, &
                        0, 0, 9, 10], DFP), [n, n], ORDER=[2, 1])
!! tridiagonal matrix, given row by row

! Test 1: one row from a row vector (csrMat_setRow1)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: expected(n, n)

  CALL InitiateCSR(mat, Ad)
  CALL SetRow(obj=mat, irow=2, &
              VALUE=[11.0_DFP, 12.0_DFP, 13.0_DFP, 14.0_DFP])

  ! column 4 is not stored in row 2, so 14 is not used
  expected = Ad
  expected(2, :) = [11.0_DFP, 12.0_DFP, 13.0_DFP, 0.0_DFP]
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetRow(irow, value(:)): row 2")
  CALL OK(SIZE(mat%A) .EQ. 10, "SetRow(irow, value(:)): pattern kept")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: one row from a scalar (csrMat_setRow3)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: expected(n, n)

  CALL InitiateCSR(mat, Ad)
  CALL SetRow(obj=mat, irow=3, VALUE=0.0_DFP)

  ! the entries are zero, but they stay in the pattern
  expected = Ad
  expected(3, :) = 0.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetRow(irow, value): row 3 is zero")
  CALL OK(mat%csr%IA(4) - mat%csr%IA(3) .EQ. 3, &
          "SetRow(irow, value): row 3 keeps 3 entries")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 3: several rows from one row vector (csrMat_setRow1b)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: expected(n, n)

  CALL InitiateCSR(mat, Ad)
  ! the same row vector is used for each row in irow
  CALL SetRow(obj=mat, irow=[1, 4], &
              VALUE=[-1.0_DFP, -2.0_DFP, -3.0_DFP, -4.0_DFP])

  expected = Ad
  expected(1, :) = [-1.0_DFP, -2.0_DFP, 0.0_DFP, 0.0_DFP]
  expected(4, :) = [0.0_DFP, 0.0_DFP, -3.0_DFP, -4.0_DFP]
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetRow(irow(:), value(:)): rows 1 and 4")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 4: several rows from a scalar (csrMat_setRow3b)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: expected(n, n)

  CALL InitiateCSR(mat, Ad)
  CALL SetRow(obj=mat, irow=[2, 3], VALUE=5.0_DFP)

  expected = Ad
  expected(2, :) = [5.0_DFP, 5.0_DFP, 5.0_DFP, 0.0_DFP]
  expected(3, :) = [0.0_DFP, 5.0_DFP, 5.0_DFP, 5.0_DFP]
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetRow(irow(:), value): rows 2 and 3")
  CALL DEALLOCATE(mat)
END BLOCK

CONTAINS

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

! Dense copy of a CSR matrix, read from IA, JA and A
FUNCTION ToDense(mat) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: mat
  REAL(DFP) :: ans(mat%csr%nrow, mat%csr%ncol)

  INTEGER(I4B) :: ii, kk

  ans = 0.0_DFP
  DO ii = 1, mat%csr%nrow
    DO kk = mat%csr%IA(ii), mat%csr%IA(ii + 1) - 1
      ans(ii, mat%csr%JA(kk)) = mat%A(kk)
    END DO
  END DO
END FUNCTION ToDense

END PROGRAM main
