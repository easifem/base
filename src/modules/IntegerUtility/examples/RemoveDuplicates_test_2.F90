!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: RemoveDuplicates, unallocated vectors and bounds (issue 809)

PROGRAM main
USE GlobalData, ONLY: I4B
USE IntegerUtility, ONLY: RemoveDuplicates
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a vector that was never allocated is not changed
BLOCK
  INTEGER(I4B), ALLOCATABLE :: avec(:)
  CALL RemoveDuplicates(avec)
  CALL OK(.NOT. ALLOCATED(avec), "never allocated")
END BLOCK

! Test 2: a vector of size zero is not changed
BLOCK
  INTEGER(I4B), ALLOCATABLE :: avec(:)
  ALLOCATE (avec(0))
  CALL RemoveDuplicates(avec)
  CALL OK(ALLOCATED(avec), "empty vector is still allocated")
  CALL OK(SIZE(avec) .EQ. 0_I4B, "empty vector is still empty")
END BLOCK

! Test 3: the lower bound of the vector is not 1
BLOCK
  INTEGER(I4B), ALLOCATABLE :: avec(:)
  ALLOCATE (avec(0:4))
  avec(0:4) = [3_I4B, 1_I4B, 3_I4B, 2_I4B, 1_I4B]
  CALL RemoveDuplicates(avec)
  CALL OK(SIZE(avec) .EQ. 3_I4B, "size, lower bound 0")
  CALL OK(ALL(avec .EQ. [1_I4B, 2_I4B, 3_I4B]), "entries, lower bound 0")
END BLOCK

END PROGRAM main
