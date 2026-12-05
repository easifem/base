!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: SetSparsity(obj) gives a valid empty pattern
!
! Description:
!   Initiate is called with the default nnz (zero), and the final
!   SetSparsity call comes without any SetSparsity(obj, row, col).
!   The result must be a valid empty CSR pattern: nnz is zero,
!   IA is [1, 1, ..., 1], and JA is allocated with size zero.
!
!   Test 2 uses a matrix with more columns than rows.

PROGRAM main
USE BaseType, ONLY: CSRSparsity_
USE CSRSparsity_Method, ONLY: DEALLOCATE
USE CSRSparsity_Method, ONLY: GetNNZ
USE CSRSparsity_Method, ONLY: Initiate
USE CSRSparsity_Method, ONLY: SetSparsity
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: square matrix with no entries
BLOCK
  TYPE(CSRSparsity_) :: csr
  CALL Initiate(obj=csr, ncol=3_I4B, nrow=3_I4B)
  CALL SetSparsity(obj=csr)
  CALL OK(csr%isSparsityLock, "square: isSparsityLock")
  CALL OK(GetNNZ(obj=csr) .EQ. 0_I4B, "square: nnz")
  CALL OK(ALL(csr%IA .EQ. 1_I4B), "square: IA")
  CALL OK(ALLOCATED(csr%JA), "square: JA allocated")
  CALL OK(SIZE(csr%JA) .EQ. 0, "square: SIZE(JA)")
  CALL DEALLOCATE (csr)
END BLOCK

! Test 2: rectangular matrix (2 rows, 4 columns) with no entries
BLOCK
  TYPE(CSRSparsity_) :: csr
  CALL Initiate(obj=csr, ncol=4_I4B, nrow=2_I4B)
  CALL SetSparsity(obj=csr)
  CALL OK(GetNNZ(obj=csr) .EQ. 0_I4B, "rect: nnz")
  CALL OK(SIZE(csr%IA) .EQ. 3, "rect: SIZE(IA)")
  CALL OK(ALL(csr%IA .EQ. 1_I4B), "rect: IA")
  CALL OK(ALLOCATED(csr%JA), "rect: JA allocated")
  CALL OK(SIZE(csr%JA) .EQ. 0, "rect: SIZE(JA)")
  CALL DEALLOCATE (csr)
END BLOCK

END PROGRAM main
