!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: SetSparsity(obj) sets A to zero when the number of entries changes
!
! Description:
!   The matrix is initiated with room for 4 entries, and A gets nonzero
!   values. The pattern then gets 2 entries, (3,3) and (1,1).
!   SetSparsity(obj) resizes A to 2 entries. The old values belong to
!   no entry of the new pattern, so A must be zero. Before the fix
!   (1,1) got 1 and (3,3) got 2.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetSparsity
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat

CALL Initiate(obj=mat, ncol=3_I4B, nrow=3_I4B, nnz=4_I4B)
mat%A = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
CALL SetSparsity(obj=mat, row=3_I4B, col=[3_I4B])
CALL SetSparsity(obj=mat, row=1_I4B, col=[1_I4B])
CALL SetSparsity(mat)

CALL OK(mat%csr%nnz .EQ. 2_I4B, "nnz")
CALL OK(ALL(mat%csr%IA .EQ. [1, 2, 2, 3]), "IA")
CALL OK(ALL(mat%csr%JA .EQ. [1, 3]), "JA")
CALL OK(SIZE(mat%A) .EQ. 2_I4B, "size of A")
CALL OK(ALL(mat%A .EQ. 0.0_DFP), "old values are not kept")

CALL DEALLOCATE(mat)

END PROGRAM main
