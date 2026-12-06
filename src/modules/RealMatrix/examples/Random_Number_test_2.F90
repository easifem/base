!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: RANDOM_NUMBER on an empty RealMatrix_ without m and n

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE RealMatrix_Method, ONLY: RANDOM_NUMBER
USE RealMatrix_Method, ONLY: TotalDimension
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: an empty matrix stays empty, and the call does not crash
BLOCK
  TYPE(RealMatrix_) :: obj
  CALL RANDOM_NUMBER(obj)
  CALL OK(.NOT. ALLOCATED(obj%val), "RANDOM_NUMBER: empty stays empty")
  CALL OK(TotalDimension(obj) .EQ. 0, &
          "RANDOM_NUMBER: empty has total dimension 0")
END BLOCK

END PROGRAM main
