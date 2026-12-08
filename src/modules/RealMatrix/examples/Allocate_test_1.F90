!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Allocate of RealMatrix_

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: ALLOCATE
USE RealMatrix_Method, ONLY: Shape
USE RealMatrix_Method, ONLY: TotalDimension
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealMatrix_) :: obj

! Test 1: Allocate gives the requested shape
BLOCK
  CALL ALLOCATE(obj, [3_I4B, 2_I4B])
  CALL OK(ALL(Shape(obj) .EQ. [3, 2]), "Allocate: shape")
END BLOCK

! Test 2: all entries are zero
BLOCK
  CALL OK(ALL(obj%val .EQ. 0.0_DFP), "Allocate: entries are zero")
END BLOCK

! Test 3: total dimension is 2
BLOCK
  CALL OK(TotalDimension(obj) .EQ. 2, "Allocate: total dimension")
END BLOCK

! Test 4: Allocate again with a new shape replaces old data
BLOCK
  obj%val = 5.0_DFP
  CALL ALLOCATE(obj, [2_I4B, 4_I4B])
  CALL OK(ALL(Shape(obj) .EQ. [2, 4]), "Allocate: new shape")
  CALL OK(ALL(obj%val .EQ. 0.0_DFP), "Allocate: new entries are zero")
END BLOCK

! Test 5: Allocate with the same shape sets entries to zero
BLOCK
  obj%val = 5.0_DFP
  CALL ALLOCATE(obj, [2_I4B, 4_I4B])
  CALL OK(ALL(obj%val .EQ. 0.0_DFP), "Allocate: same shape is zeroed")
END BLOCK

END PROGRAM main
