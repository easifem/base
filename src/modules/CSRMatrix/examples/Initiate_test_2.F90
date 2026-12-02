!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Initiate a CSR matrix from a sparsity pattern (Initiate2)
!
! Description:
!   A CSRSparsity_ object is initiated from IA and JA. The matrix is
!   then initiated from it. The matrix gets its own copy of the
!   pattern: a later change of the pattern does not change the matrix.
!   A has one zero value for each stored entry.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: CSRSparsity_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetNNZ
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Shape
USE CSRSparsity_Method, ONLY: DEALLOCATE
USE CSRSparsity_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat
TYPE(CSRSparsity_) :: csr

!   | x 0 0 x |
!   | 0 x 0 0 |
!   | 0 0 x 0 |
CALL Initiate(obj=csr, IA=[1, 3, 4, 5], JA=[1, 4, 2, 3], ncol=4)

CALL Initiate(obj=mat, csr=csr, matrixProp="SYM")

! Test 1: shape, nnz and values
CALL OK(ALL(Shape(mat) .EQ. [3, 4]), "Initiate2: shape")
CALL OK(GetNNZ(mat) .EQ. 4, "Initiate2: nnz")
CALL OK(SIZE(mat%A) .EQ. 4, "Initiate2: size of A is nnz")
CALL OK(ALL(mat%A .EQ. 0.0_DFP), "Initiate2: A is zero")
CALL OK(TRIM(mat%matrixProp) .EQ. "SYM", "Initiate2: matrixProp")
CALL OK(mat%csrOwnership, "Initiate2: csrOwnership is true")

! Test 2: the pattern is copied
CALL OK(ALL(mat%csr%IA .EQ. [1, 3, 4, 5]), "Initiate2: IA is copied")
CALL OK(ALL(mat%csr%JA .EQ. [1, 4, 2, 3]), "Initiate2: JA is copied")

! Test 3: the matrix keeps its copy when the pattern changes
CALL DEALLOCATE(csr)
CALL OK(ALLOCATED(mat%csr%JA), "Initiate2: copy kept after csr is freed")
CALL OK(GetNNZ(mat) .EQ. 4, "Initiate2: nnz kept after csr is freed")

CALL DEALLOCATE(mat)
END PROGRAM main
