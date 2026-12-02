!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: IndexValue(indx, val) with a vector of indices and of values

PROGRAM main
USE BaseType, ONLY: IndexValue_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE IndexValue_Method, ONLY: IndexValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP

! Test 1: each index gets its own value
BLOCK
  TYPE(IndexValue_), ALLOCATABLE :: obj(:)

  obj = IndexValue([4, 2, 9], [0.5_DFP, -1.5_DFP, 3.0_DFP])
  CALL OK(SIZE(obj) .EQ. 3, "size is SIZE(indx)")
  CALL OK(ALL(obj%indx .EQ. [4, 2, 9]), "indx")
  CALL OK(ALL(ABS(obj%val - [0.5_DFP, -1.5_DFP, 3.0_DFP]) .LT. tol), "val")
END BLOCK

! Test 2: one entry
BLOCK
  TYPE(IndexValue_), ALLOCATABLE :: obj(:)

  obj = IndexValue(indx=[5], val=[2.0_DFP])
  CALL OK(SIZE(obj) .EQ. 1, "one entry: size")
  CALL OK(obj(1)%indx .EQ. 5, "one entry: indx")
  CALL OK(ABS(obj(1)%val - 2.0_DFP) .LT. tol, "one entry: val")
END BLOCK

! Test 3: empty input gives an empty result
BLOCK
  TYPE(IndexValue_), ALLOCATABLE :: obj(:)
  INTEGER(I4B) :: indx(0)
  REAL(DFP) :: val(0)

  obj = IndexValue(indx, val)
  CALL OK(ALLOCATED(obj), "empty: allocated")
  CALL OK(SIZE(obj) .EQ. 0, "empty: size is 0")
END BLOCK

END PROGRAM main
