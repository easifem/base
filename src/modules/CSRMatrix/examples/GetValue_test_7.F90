!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: GetValue (block copy) reports blocks of a different size
!
! Description:
!   Regression test of issue 1019. obj1 has one variable on 3 nodes,
!   obj2 has one variable on 2 nodes. GetValue(obj1, obj2, ierr) copies
!   a block of obj1 into obj2, so the blocks have a different size.
!   Before the fix, ierr stayed 0 and the copy read outside the block.
!   Now ierr is 1 and obj2 does not change.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: DOF_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetValue
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Set
USE CSRMatrix_Method, ONLY: SetSparsity
USE DOF_Method, ONLY: DOFInitiate => Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat1, mat2, mat3
TYPE(DOF_) :: dof1, dof2
INTEGER(I4B) :: ii, ierr

! obj1: 3 by 3, all entries 1
CALL DOFInitiate(obj=dof1, tNodes=[3_I4B], names=["U"], &
                 spacecompo=[1_I4B], timecompo=[1_I4B], &
                 storagefmt=FMT_NODES)
CALL Initiate(obj=mat1, nrow=3, ncol=3, idof=dof1, jdof=dof1)
DO ii = 1, 3
  CALL SetSparsity(obj=mat1, row=ii, col=[1_I4B, 2_I4B, 3_I4B])
END DO
CALL SetSparsity(obj=mat1)
CALL Set(obj=mat1, VALUE=1.0_DFP)

! obj2: 2 by 2, all entries 5
CALL DOFInitiate(obj=dof2, tNodes=[2_I4B], names=["U"], &
                 spacecompo=[1_I4B], timecompo=[1_I4B], &
                 storagefmt=FMT_NODES)
CALL Initiate(obj=mat2, nrow=2, ncol=2, idof=dof2, jdof=dof2)
DO ii = 1, 2
  CALL SetSparsity(obj=mat2, row=ii, col=[1_I4B, 2_I4B])
END DO
CALL SetSparsity(obj=mat2)
CALL Set(obj=mat2, VALUE=5.0_DFP)

! Test 1: blocks of a different size
ierr = -1
CALL GetValue(obj1=mat1, obj2=mat2, ierr=ierr)
CALL OK(ierr .EQ. 1, "different size: ierr is 1")
CALL OK(ALL(ABS(mat2%A - 5.0_DFP) .LT. tol), &
        "different size: obj2 is not changed")

! Test 2: blocks of the same size still give ierr = 0
CALL Initiate(obj=mat3, obj2=mat1)
CALL Set(obj=mat3, VALUE=0.0_DFP)
ierr = -1
CALL GetValue(obj1=mat1, obj2=mat3, ierr=ierr)
CALL OK(ierr .EQ. 0, "same size: ierr is 0")
CALL OK(ALL(ABS(mat3%A - 1.0_DFP) .LT. tol), "same size: block copied")

CALL DEALLOCATE(mat1)
CALL DEALLOCATE(mat2)
CALL DEALLOCATE(mat3)

END PROGRAM main
