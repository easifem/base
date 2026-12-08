!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Deallocate a CSR matrix
!
! Description:
!   A matrix built from IA, JA and A is deallocated. The values and
!   the sparsity pattern are freed, the sizes are 0, matrixProp is
!   UNSYM, the total dimension is 2 and csrOwnership is true, the
!   defaults of the type. Deallocating twice is safe.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetNNZ
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Shape
USE CSRMatrix_Method, ONLY: TotalDimension
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat

CALL Initiate(obj=mat, A=[1.0_DFP, 2.0_DFP, 3.0_DFP], &
              IA=[1, 2, 3, 4], JA=[1, 2, 3], matrixProp="SYM")
CALL DEALLOCATE(mat)

! Test 1: memory is freed
CALL OK(.NOT. ALLOCATED(mat%A), "Deallocate: A is freed")
CALL OK(.NOT. ALLOCATED(mat%csr%IA), "Deallocate: IA is freed")
CALL OK(.NOT. ALLOCATED(mat%csr%JA), "Deallocate: JA is freed")

! Test 2: sizes and flags are reset
CALL OK(ALL(Shape(mat) .EQ. [0, 0]), "Deallocate: shape is [0, 0]")
CALL OK(GetNNZ(mat) .EQ. 0, "Deallocate: nnz is 0")
CALL OK(.NOT. mat%csr%isInitiated, "Deallocate: csr is not initiated")
CALL OK(mat%csrOwnership, "Deallocate: csrOwnership is true (default)")
CALL OK(TRIM(mat%matrixProp) .EQ. "UNSYM", "Deallocate: matrixProp UNSYM")
CALL OK(TotalDimension(mat) .EQ. 2, "Deallocate: total dimension is 2")

! Test 3: deallocating an empty matrix again is safe
CALL DEALLOCATE(mat)
CALL OK(GetNNZ(mat) .EQ. 0, "Deallocate: second call is safe")
END PROGRAM main
