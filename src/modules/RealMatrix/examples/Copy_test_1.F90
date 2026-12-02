!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Copy between RealMatrix_ and 2D arrays

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE RealMatrix_Method, ONLY: ASSIGNMENT(=)
USE RealMatrix_Method, ONLY: Copy
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: TotalDimension
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealMatrix_) :: obj
REAL(DFP) :: val(2, 3)

val = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP], &
              [2, 3])
CALL Initiate(obj, val)

! Test 1: copy a RealMatrix_ into a 2D array
BLOCK
  REAL(DFP), ALLOCATABLE :: arr(:, :)
  CALL Copy(obj, arr)
  CALL OK(ALL(arr .EQ. val), "Copy1: RealMatrix_ to 2D array")
END BLOCK

! Test 2: copy a RealMatrix_ into another RealMatrix_
BLOCK
  TYPE(RealMatrix_) :: to
  CALL Copy(obj, to)
  CALL OK(ALL(to%val .EQ. val), "Copy2: values")
  CALL OK(TotalDimension(to) .EQ. 2, "Copy2: total dimension")
END BLOCK

! Test 3: assignment between RealMatrix_ objects uses Copy2
BLOCK
  TYPE(RealMatrix_) :: to
  to = obj
  CALL OK(ALL(to%val .EQ. val), "Copy2: assignment")
END BLOCK

! Test 4: copy a 2D array into a RealMatrix_
BLOCK
  TYPE(RealMatrix_) :: to
  CALL Copy(TRANSPOSE(val), to)
  CALL OK(ALL(to%val .EQ. TRANSPOSE(val)), "Copy3: values")
  CALL OK(TotalDimension(to) .EQ. 2, "Copy3: total dimension")
END BLOCK

! Test 5: the copy is independent of the source
BLOCK
  TYPE(RealMatrix_) :: to
  to = obj
  to%val(1, 1) = -1.0_DFP
  CALL OK(obj%val(1, 1) .EQ. 1.0_DFP, "Copy2: source is unchanged")
END BLOCK

END PROGRAM main
