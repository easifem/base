!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing GetIndex for a scalar value with tol
!
! GetIndex returns the first entry within tol of the value, or 0 if
! no entry is that close. The default tol is 1.0E-10. The scalar and
! the vector overloads give the same result.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE RealVector_Method, ONLY: GetIndex
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a value far from all entries gives 0
BLOCK
  TYPE(RealVector_) :: obj
  obj = [1.0_DFP, 2.0_DFP]
  CALL OK(GetIndex(obj, 100.0_DFP) .EQ. 0, "GetIndex: missing value")
END BLOCK

! Test 2: scalar and vector overloads agree
BLOCK
  TYPE(RealVector_) :: obj
  INTEGER(I4B) :: ans(1)
  obj = [1.0_DFP, 2.0_DFP]
  ans = GetIndex(obj, [100.0_DFP])
  CALL OK(GetIndex(obj, 100.0_DFP) .EQ. ans(1), &
          "GetIndex: scalar and vector agree")
END BLOCK

! Test 3: tol is used
BLOCK
  TYPE(RealVector_) :: obj
  obj = [1.0_DFP, 2.0_DFP]
  CALL OK(GetIndex(obj, 1.1_DFP, tol=1.0E-3_DFP) .EQ. 0, &
          "GetIndex: small tol, no match")
  CALL OK(GetIndex(obj, 1.9_DFP, tol=0.2_DFP) .EQ. 2, &
          "GetIndex: large tol, match")
END BLOCK

! Test 4: unallocated vector gives 0
BLOCK
  TYPE(RealVector_) :: obj
  CALL OK(GetIndex(obj, 1.0_DFP) .EQ. 0, "GetIndex: unallocated")
END BLOCK

END PROGRAM main
