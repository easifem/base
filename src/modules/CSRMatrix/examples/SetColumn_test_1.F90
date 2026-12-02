!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: SetColumn with a column index (csrMat_setColumn1, 1b, 3, 3b)
!
! Description:
!   A 4 by 4 sparse matrix is used. SetColumn writes only the stored
!   entries of the given columns. Entry `(i, j)` gets `value(i)` when
!   `value` is a vector, and `value` when it is a scalar. Rows that do
!   not store the column are left unchanged, and no entry is added.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetColumn
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: Ad(n, n) = TRANSPOSE(RESHAPE(REAL([ &
                        1, 2, 0, 0, &
                        0, 3, 4, 0, &
                        5, 0, 6, 7, &
                        0, 8, 0, 9], DFP), [n, n]))
!! sparse matrix, given row by row; zeros are not stored

TYPE(CSRMatrix_) :: mat
REAL(DFP) :: expected(n, n)
INTEGER(I4B) :: nnz0

! Test 1: one column, one value per row (csrMat_setColumn1)
BLOCK
  REAL(DFP) :: val(n)

  CALL InitiateCSR(mat, Ad)
  nnz0 = mat%csr%nnz
  val = [10.0_DFP, 20.0_DFP, 30.0_DFP, 40.0_DFP]

  CALL SetColumn(obj=mat, icolumn=2, VALUE=val)

  ! row 3 does not store column 2, so (3, 2) stays zero
  expected = Ad
  expected(1, 2) = 10.0_DFP
  expected(2, 2) = 20.0_DFP
  expected(4, 2) = 40.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetColumn(icolumn, value(:)): stored entries of column 2")
  CALL OK(mat%csr%nnz .EQ. nnz0, &
          "SetColumn(icolumn, value(:)): no entry is added")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: several columns, one value per row (csrMat_setColumn1b)
BLOCK
  REAL(DFP) :: val(n)

  CALL InitiateCSR(mat, Ad)
  val = [11.0_DFP, 12.0_DFP, 13.0_DFP, 14.0_DFP]

  CALL SetColumn(obj=mat, icolumn=[1, 4], VALUE=val)

  ! every column gets the same vector val
  expected = Ad
  expected(1, 1) = 11.0_DFP
  expected(3, 1) = 13.0_DFP
  expected(3, 4) = 13.0_DFP
  expected(4, 4) = 14.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetColumn(icolumn(:), value(:)): columns 1 and 4")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 3: one column, one scalar value (csrMat_setColumn3)
BLOCK
  CALL InitiateCSR(mat, Ad)

  CALL SetColumn(obj=mat, icolumn=3, VALUE=-1.0_DFP)

  expected = Ad
  expected(2, 3) = -1.0_DFP
  expected(3, 3) = -1.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetColumn(icolumn, value): stored entries of column 3")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 4: several columns, one scalar value (csrMat_setColumn3b)
BLOCK
  CALL InitiateCSR(mat, Ad)

  CALL SetColumn(obj=mat, icolumn=[1, 2], VALUE=0.5_DFP)

  expected = Ad
  expected(1, 1) = 0.5_DFP
  expected(3, 1) = 0.5_DFP
  expected(1, 2) = 0.5_DFP
  expected(2, 2) = 0.5_DFP
  expected(4, 2) = 0.5_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetColumn(icolumn(:), value): columns 1 and 2")
  CALL DEALLOCATE(mat)
END BLOCK

CONTAINS

! CSR matrix with the nonzero entries of a dense matrix
SUBROUTINE InitiateCSR(obj, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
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
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz), &
                ncol=SIZE(dense, 2))
END SUBROUTINE InitiateCSR

! Dense copy of a CSR matrix
FUNCTION ToDense(obj) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  REAL(DFP) :: ans(obj%csr%nrow, obj%csr%ncol)

  INTEGER(I4B) :: ii, kk

  ans = 0.0_DFP
  DO ii = 1, obj%csr%nrow
    DO kk = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
      ans(ii, obj%csr%JA(kk)) = obj%A(kk)
    END DO
  END DO
END FUNCTION ToDense

END PROGRAM main
