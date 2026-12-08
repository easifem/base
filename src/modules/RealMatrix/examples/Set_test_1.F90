!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Set of RealMatrix_ with a 2D array, an entry or a block

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: Set
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Set with a 2D array replaces all values
BLOCK
  TYPE(RealMatrix_) :: obj
  REAL(DFP) :: val(2, 3)
  val = 4.0_DFP
  CALL Set(obj, val)
  CALL OK(ALL(SHAPE(obj%val) .EQ. [2, 3]), "Set1: shape")
  CALL OK(ALL(obj%val .EQ. 4.0_DFP), "Set1: values")
END BLOCK

! Test 2: Set one entry with row and col
BLOCK
  TYPE(RealMatrix_) :: obj
  CALL Initiate(obj, [3_I4B, 3_I4B])
  CALL Set(obj, val=5.0_DFP, row=2_I4B, col=3_I4B)
  CALL OK(obj%val(2, 3) .EQ. 5.0_DFP, "Set2: entry is set")
  CALL OK(SUM(obj%val) .EQ. 5.0_DFP, "Set2: other entries unchanged")
END BLOCK

! Test 3: Set a block with lists of rows and columns
BLOCK
  TYPE(RealMatrix_) :: obj
  REAL(DFP) :: val(2, 2)
  CALL Initiate(obj, [3_I4B, 3_I4B])
  val = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], [2, 2])
  CALL Set(obj, val=val, row=[1_I4B, 3_I4B], col=[2_I4B, 3_I4B])
  CALL OK(obj%val(1, 2) .EQ. 1.0_DFP .AND. obj%val(3, 2) .EQ. 2.0_DFP &
          .AND. obj%val(1, 3) .EQ. 3.0_DFP .AND. &
          obj%val(3, 3) .EQ. 4.0_DFP, "Set3: block values")
  CALL OK(SUM(obj%val) .EQ. 10.0_DFP, "Set3: other entries unchanged")
END BLOCK

END PROGRAM main
