!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Permute a CSR matrix with SparseMatrixReOrdering_ objects
!
! Description:
!   Regression test for easifem/base#986. Before the fix, Permute with
!   SparseMatrixReOrdering_ arguments was not public, so this program
!   did not compile.
!
!   The orderings are set by hand, so the test does not need Metis.
!   Row i of the result is row rowPERM%PERM(i) of the matrix, and
!   column j of the result is column colPERM%PERM(j). Thus the dense
!   form of the result is Ad(rowPERM%PERM, colPERM%PERM).

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: SparseMatrixReOrdering_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Permute
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: Ad(n, n) = RESHAPE([ &
                        1.0_DFP, 2.0_DFP, 0.0_DFP, 0.0_DFP, &
                        3.0_DFP, 4.0_DFP, 5.0_DFP, 0.0_DFP, &
                        0.0_DFP, 6.0_DFP, 7.0_DFP, 8.0_DFP, &
                        9.0_DFP, 0.0_DFP, 0.0_DFP, 10.0_DFP], &
                        [n, n], ORDER=[2, 1])
!! matrix given row by row
TYPE(CSRMatrix_) :: mat
TYPE(SparseMatrixReOrdering_) :: rowOrder, colOrder

CALL InitiateCSR(mat, Ad)
CALL SetOrdering(rowOrder, [2, 3, 4, 1])
CALL SetOrdering(colOrder, [4, 3, 2, 1])

! Test 1: different row and column orderings
BLOCK
  TYPE(CSRMatrix_) :: matOut

  matOut = Permute(obj=mat, rowPERM=rowOrder, colPERM=colOrder)
  CALL OK(ALL(ToDense(matOut) .EQ. &
              Ad(rowOrder%PERM, colOrder%PERM)), &
          "row and col: values")
  CALL DEALLOCATE(matOut)
END BLOCK

! Test 2: the same ordering for rows and columns
BLOCK
  TYPE(CSRMatrix_) :: matOut

  matOut = Permute(obj=mat, rowPERM=rowOrder, colPERM=rowOrder)
  CALL OK(ALL(ToDense(matOut) .EQ. &
              Ad(rowOrder%PERM, rowOrder%PERM)), &
          "symmetric: values")
  CALL DEALLOCATE(matOut)
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Ordering with the given PERM, and IPERM its inverse
SUBROUTINE SetOrdering(obj, perm)
  TYPE(SparseMatrixReOrdering_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: perm(:)

  INTEGER(I4B) :: ii

  obj%name = "manual"
  obj%PERM = perm
  ALLOCATE (obj%IPERM(SIZE(perm)))
  DO ii = 1, SIZE(perm)
    obj%IPERM(perm(ii)) = ii
  END DO
END SUBROUTINE SetOrdering

! Dense form of a CSR matrix with n rows and n columns
FUNCTION ToDense(obj) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  REAL(DFP) :: ans(n, n)

  INTEGER(I4B) :: irow, pos

  ans = 0.0_DFP
  DO irow = 1, n
    DO pos = obj%csr%IA(irow), obj%csr%IA(irow + 1) - 1
      ans(irow, obj%csr%JA(pos)) = obj%A(pos)
    END DO
  END DO
END FUNCTION ToDense

! CSR matrix with the nonzero entries of a dense matrix
SUBROUTINE InitiateCSR(obj, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: dense(:, :)

  REAL(DFP) :: A(SIZE(dense))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(SIZE(dense)), irow, jcol, nnz

  nnz = 0
  IA(1) = 1
  DO irow = 1, SIZE(dense, 1)
    DO jcol = 1, SIZE(dense, 2)
      IF (dense(irow, jcol) .NE. 0.0_DFP) THEN
        nnz = nnz + 1
        A(nnz) = dense(irow, jcol)
        JA(nnz) = jcol
      END IF
    END DO
    IA(irow + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE InitiateCSR

END PROGRAM main
