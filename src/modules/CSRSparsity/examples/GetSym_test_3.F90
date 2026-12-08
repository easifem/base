!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: GetSym(obj, from) replaces obj by its symmetric pattern
!
! Description:
!   The in-place form gives the same pattern as
!   GetSym(obj, symObj, from). An invalid from leaves obj unchanged.

PROGRAM main
USE BaseType, ONLY: CSRSparsity_
USE CSRSparsity_Method, ONLY: DEALLOCATE
USE CSRSparsity_Method, ONLY: GetSym
USE CSRSparsity_Method, ONLY: Initiate
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: symIA(4) = [1, 4, 6, 8]
INTEGER(I4B), PARAMETER :: symJA(7) = [1, 2, 3, 1, 2, 1, 3]
INTEGER(I4B), PARAMETER :: symDiag(3) = [1, 5, 7]

! Test 1: from the upper triangle
BLOCK
  TYPE(CSRSparsity_) :: csr
  CALL Initiate(obj=csr, IA=[1_I4B, 4_I4B, 5_I4B, 6_I4B], &
                JA=[1_I4B, 2_I4B, 3_I4B, 2_I4B, 3_I4B])
  CALL GetSym(obj=csr, from="U")
  CALL OK(csr%nnz .EQ. 7_I4B, "U: nnz")
  CALL OK(csr%isDiagStored, "U: isDiagStored")
  CALL OK(ALL(csr%IA .EQ. symIA), "U: IA")
  CALL OK(ALL(csr%JA .EQ. symJA), "U: JA")
  CALL OK(ALL(csr%idiag .EQ. symDiag), "U: idiag")
  CALL DEALLOCATE (csr)
END BLOCK

! Test 2: from the lower triangle
BLOCK
  TYPE(CSRSparsity_) :: csr
  CALL Initiate(obj=csr, IA=[1_I4B, 2_I4B, 4_I4B, 6_I4B], &
                JA=[1_I4B, 1_I4B, 2_I4B, 1_I4B, 3_I4B])
  CALL GetSym(obj=csr, from="l")
  CALL OK(csr%nnz .EQ. 7_I4B, "L: nnz")
  CALL OK(ALL(csr%IA .EQ. symIA), "L: IA")
  CALL OK(ALL(csr%JA .EQ. symJA), "L: JA")
  CALL DEALLOCATE (csr)
END BLOCK

! Test 3: invalid from leaves obj unchanged
BLOCK
  TYPE(CSRSparsity_) :: csr
  CALL Initiate(obj=csr, IA=[1_I4B, 3_I4B, 4_I4B], &
                JA=[1_I4B, 2_I4B, 2_I4B])
  CALL GetSym(obj=csr, from="X")
  CALL OK(csr%nnz .EQ. 3_I4B, "invalid from: nnz")
  CALL OK(ALL(csr%JA .EQ. [1, 2, 2]), "invalid from: JA")
  CALL DEALLOCATE (csr)
END BLOCK

END PROGRAM main
