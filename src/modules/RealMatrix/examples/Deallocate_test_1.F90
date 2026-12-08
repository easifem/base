!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Deallocate of RealMatrix_

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: DEALLOCATE
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: TotalDimension
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealMatrix_) :: obj

! Test 1: Deallocate frees the data and resets total dimension
BLOCK
  CALL Initiate(obj, [2_I4B, 2_I4B])
  CALL DEALLOCATE(obj)
  CALL OK(.NOT. ALLOCATED(obj%val), "Deallocate: data is freed")
  CALL OK(TotalDimension(obj) .EQ. 0, "Deallocate: total dimension 0")
END BLOCK

! Test 2: Deallocate on an empty object is safe
BLOCK
  CALL DEALLOCATE(obj)
  CALL OK(.NOT. ALLOCATED(obj%val), "Deallocate: empty object")
END BLOCK

END PROGRAM main
