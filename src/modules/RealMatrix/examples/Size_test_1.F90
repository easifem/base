!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Size of RealMatrix_

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: DEALLOCATE
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: Size
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealMatrix_) :: obj

CALL Initiate(obj, 4_I4B, 3_I4B)

! Test 1: number of rows
BLOCK
  CALL OK(Size(obj, 1_I4B) .EQ. 4, "Size: number of rows")
END BLOCK

! Test 2: number of columns
BLOCK
  CALL OK(Size(obj, 2_I4B) .EQ. 3, "Size: number of columns")
END BLOCK

! Test 3: without dims, Size returns rows times columns
BLOCK
  CALL OK(Size(obj) .EQ. 12, "Size: total number of entries")
END BLOCK

! Test 4: an empty matrix has size zero
BLOCK
  CALL DEALLOCATE(obj)
  CALL OK(Size(obj) .EQ. 0, "Size: empty matrix")
  CALL OK(Size(obj, 1_I4B) .EQ. 0, "Size: rows of empty matrix")
END BLOCK

END PROGRAM main
