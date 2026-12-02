!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: SetSparsity for many rows at once, columns in IntVector_
!
! Description:
!   A 4 x 4 matrix with one scalar DOF. SetSparsity(obj, row, col) gets
!   an array of row numbers and an array of IntVector_; col(i) holds the
!   column indices of row(i). The result is compared with the same
!   pattern given row by row. An empty list of rows adds nothing.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: IntVector_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetSparsity
USE GlobalData, ONLY: I4B
USE IntVector_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: three rows in one call
BLOCK
  TYPE(CSRMatrix_) :: mat
  TYPE(IntVector_) :: col(3)
  CALL Initiate(obj=mat, ncol=4_I4B, nrow=4_I4B)
  CALL Initiate(obj=col(1), val=[3_I4B, 1_I4B, 2_I4B])
  CALL Initiate(obj=col(2), val=[4_I4B, 4_I4B])
  CALL Initiate(obj=col(3), val=[1_I4B, 4_I4B])
  CALL SetSparsity(obj=mat, row=[1_I4B, 2_I4B, 4_I4B], col=col)
  CALL SetSparsity(mat)
  CALL OK(mat%csr%nnz .EQ. 6_I4B, "many rows: nnz")
  CALL OK(ALL(mat%csr%IA .EQ. [1, 4, 5, 5, 7]), "many rows: IA")
  CALL OK(ALL(mat%csr%JA .EQ. [1, 2, 3, 4, 1, 4]), "many rows: JA")
  CALL OK(SIZE(mat%A) .EQ. 6_I4B, "many rows: size of A")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: same pattern as SetSparsity(obj, row, col) row by row
BLOCK
  TYPE(CSRMatrix_) :: mat1, mat2
  TYPE(IntVector_) :: col(2)
  CALL Initiate(obj=mat1, ncol=4_I4B, nrow=4_I4B)
  CALL Initiate(obj=mat2, ncol=4_I4B, nrow=4_I4B)
  CALL Initiate(obj=col(1), val=[2_I4B, 3_I4B])
  CALL Initiate(obj=col(2), val=[4_I4B, 1_I4B])
  CALL SetSparsity(obj=mat1, row=[3_I4B, 1_I4B], col=col)
  CALL SetSparsity(obj=mat2, row=3_I4B, col=[2_I4B, 3_I4B])
  CALL SetSparsity(obj=mat2, row=1_I4B, col=[4_I4B, 1_I4B])
  CALL SetSparsity(mat1)
  CALL SetSparsity(mat2)
  CALL OK(mat1%csr%nnz .EQ. mat2%csr%nnz, "equals row-wise: nnz")
  CALL OK(ALL(mat1%csr%IA .EQ. mat2%csr%IA), "equals row-wise: IA")
  CALL OK(ALL(mat1%csr%JA .EQ. mat2%csr%JA), "equals row-wise: JA")
  CALL DEALLOCATE(mat1)
  CALL DEALLOCATE(mat2)
END BLOCK

! Test 3: no rows, the matrix has no stored entries
BLOCK
  TYPE(CSRMatrix_) :: mat
  TYPE(IntVector_) :: col(0)
  INTEGER(I4B) :: row(0)
  CALL Initiate(obj=mat, ncol=3_I4B, nrow=3_I4B)
  CALL SetSparsity(obj=mat, row=row, col=col)
  CALL SetSparsity(mat)
  CALL OK(mat%csr%nnz .EQ. 0_I4B, "no rows: nnz")
  CALL OK(ALL(mat%csr%IA .EQ. 1), "no rows: IA")
  CALL OK(SIZE(mat%A) .EQ. 0_I4B, "no rows: size of A")
  CALL DEALLOCATE(mat)
END BLOCK

END PROGRAM main
