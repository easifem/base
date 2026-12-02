!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: IndexValue(indx, val) with a scalar index and a scalar value

PROGRAM main
USE BaseType, ONLY: IndexValue_
USE GlobalData, ONLY: DFP
USE IndexValue_Method, ONLY: IndexValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP

! Test 1: positional arguments
BLOCK
  TYPE(IndexValue_) :: obj

  obj = IndexValue(3, 2.5_DFP)
  CALL OK(obj%indx .EQ. 3, "positional: indx")
  CALL OK(ABS(obj%val - 2.5_DFP) .LT. tol, "positional: val")
END BLOCK

! Test 2: keyword arguments, negative index and value
BLOCK
  TYPE(IndexValue_) :: obj

  obj = IndexValue(val=-1.0_DFP, indx=-7)
  CALL OK(obj%indx .EQ. -7, "keyword: negative indx")
  CALL OK(ABS(obj%val + 1.0_DFP) .LT. tol, "keyword: negative val")
END BLOCK

! Test 3: a new value replaces the old one
BLOCK
  TYPE(IndexValue_) :: obj

  obj = IndexValue(1, 1.0_DFP)
  obj = IndexValue(0, 0.0_DFP)
  CALL OK(obj%indx .EQ. 0, "replace: indx")
  CALL OK(ABS(obj%val) .LT. tol, "replace: val")
END BLOCK

END PROGRAM main
