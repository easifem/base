!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: GetSym(obj, symObj, from) removes the old content of symObj
!
! Description:
!   symObj holds row storage from an unfinished SetSparsity build.
!   GetSym must drop it, so that a later SetSparsity(symObj) keeps
!   the symmetric pattern.
!
!   Test 2 uses an invalid from. symObj becomes empty.

PROGRAM main
USE BaseType, ONLY: CSRSparsity_
USE CSRSparsity_Method, ONLY: DEALLOCATE
USE CSRSparsity_Method, ONLY: GetSym
USE CSRSparsity_Method, ONLY: Initiate
USE CSRSparsity_Method, ONLY: SetSparsity
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: old row storage of symObj is removed
BLOCK
  TYPE(CSRSparsity_) :: csr, sym
  CALL Initiate(obj=csr, IA=[1_I4B, 3_I4B, 4_I4B], &
                JA=[1_I4B, 2_I4B, 2_I4B])
  CALL Initiate(obj=sym, ncol=3_I4B, nrow=3_I4B)
  CALL SetSparsity(obj=sym, row=1_I4B, col=[1_I4B])
  CALL GetSym(obj=csr, symObj=sym, from="U")
  CALL OK(.NOT. ALLOCATED(sym%row), "old rows: row storage")
  CALL OK(sym%nrow .EQ. 2_I4B, "old rows: nrow")
  CALL SetSparsity(obj=sym)
  CALL OK(sym%nnz .EQ. 4_I4B, "old rows: nnz after SetSparsity")
  CALL OK(ALL(sym%IA .EQ. [1, 3, 5]), "old rows: IA")
  CALL OK(ALL(sym%JA .EQ. [1, 2, 1, 2]), "old rows: JA")
  CALL DEALLOCATE (csr)
  CALL DEALLOCATE (sym)
END BLOCK

! Test 2: invalid from gives an empty symObj
BLOCK
  TYPE(CSRSparsity_) :: csr, sym
  CALL Initiate(obj=csr, IA=[1_I4B, 3_I4B, 4_I4B], &
                JA=[1_I4B, 2_I4B, 2_I4B])
  CALL Initiate(obj=sym, ncol=3_I4B, nrow=3_I4B)
  CALL GetSym(obj=csr, symObj=sym, from="X")
  CALL OK(.NOT. sym%isInitiated, "invalid from: isInitiated")
  CALL OK(sym%nrow .EQ. 0_I4B, "invalid from: nrow")
  CALL OK(.NOT. ALLOCATED(sym%IA), "invalid from: IA")
  CALL DEALLOCATE (csr)
  CALL DEALLOCATE (sym)
END BLOCK

END PROGRAM main
