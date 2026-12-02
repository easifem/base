!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: IndexValue(indx, val) with a vector of indices and one value

PROGRAM main
USE BaseType, ONLY: IndexValue_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE IndexValue_Method, ONLY: IndexValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP

! Test 1: all indices get the same value
BLOCK
  TYPE(IndexValue_), ALLOCATABLE :: obj(:)

  obj = IndexValue([4, 2, 9], 1.5_DFP)
  CALL OK(SIZE(obj) .EQ. 3, "size is SIZE(indx)")
  CALL OK(ALL(obj%indx .EQ. [4, 2, 9]), "indx")
  CALL OK(ALL(ABS(obj%val - 1.5_DFP) .LT. tol), "same val for all")
END BLOCK

! Test 2: same result as a vector of equal values
BLOCK
  TYPE(IndexValue_), ALLOCATABLE :: obj(:), obj2(:)

  obj = IndexValue(indx=[1, 2], val=-3.0_DFP)
  obj2 = IndexValue(indx=[1, 2], val=[-3.0_DFP, -3.0_DFP])
  CALL OK(ALL(obj%indx .EQ. obj2%indx), "vector of equal values: indx")
  CALL OK(ALL(ABS(obj%val - obj2%val) .LT. tol), &
          "vector of equal values: val")
END BLOCK

! Test 3: empty input gives an empty result
BLOCK
  TYPE(IndexValue_), ALLOCATABLE :: obj(:)
  INTEGER(I4B) :: indx(0)

  obj = IndexValue(indx, 1.0_DFP)
  CALL OK(ALLOCATED(obj), "empty: allocated")
  CALL OK(SIZE(obj) .EQ. 0, "empty: size is 0")
END BLOCK

END PROGRAM main
