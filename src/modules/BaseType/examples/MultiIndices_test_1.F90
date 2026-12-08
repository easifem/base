!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Testing the default values of a few small types
!
! `MultiIndices_`, `Interval1D_` and `SparseMatrixReOrdering_` have
! default values for all their components.

PROGRAM main
USE BaseType, ONLY: Interval1D_
USE BaseType, ONLY: MultiIndices_
USE BaseType, ONLY: SparseMatrixReOrdering_
USE BaseType, ONLY: TypeSparseMatrixReOrdering
USE BaseType, ONLY: VoigtRank2Tensor_
USE BaseType, ONLY: VoigtRank2TensorPointer_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: MultiIndices_ is zero by default
BLOCK
  TYPE(MultiIndices_) :: obj
  CALL OK(obj%d .EQ. 0, "MultiIndices_%d")
  CALL OK(obj%n .EQ. 0, "MultiIndices_%n")
END BLOCK

! Test 2: Interval1D_ is zero by default
BLOCK
  TYPE(Interval1D_) :: obj
  CALL OK(obj%lower .EQ. 0.0_DFP, "Interval1D_%lower")
  CALL OK(obj%upper .EQ. 0.0_DFP, "Interval1D_%upper")
END BLOCK

! Test 3: the name of the reordering scheme is empty
BLOCK
  TYPE(SparseMatrixReOrdering_) :: obj
  obj = TypeSparseMatrixReOrdering
  CALL OK(LEN_TRIM(obj%name) .EQ. 0, "SparseMatrixReOrdering_%name")
  CALL OK(.NOT. ALLOCATED(obj%PERM), "PERM")
  CALL OK(.NOT. ALLOCATED(obj%IPERM), "IPERM")
END BLOCK

! Test 4: the pointer type has a trailing underscore
BLOCK
  TYPE(VoigtRank2TensorPointer_) :: p
  TYPE(VoigtRank2Tensor_), TARGET :: t
  CALL OK(.NOT. ASSOCIATED(p%ptr), "null by default")
  p%ptr => t
  CALL OK(ASSOCIATED(p%ptr, t), "points to the tensor")
END BLOCK

END PROGRAM main
