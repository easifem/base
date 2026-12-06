!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing GetIndex for a scalar and a vector of values

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE RealVector_Method, ONLY: GetIndex
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj

obj = [1.5_DFP, 2.5_DFP, 1.5_DFP, 4.0_DFP]

! Test 1: scalar value, first match within tol, 0 if not found
CALL OK(GetIndex(obj, 2.5_DFP) .EQ. 2, "GetIndex: scalar value")
CALL OK(GetIndex(obj, 1.5_DFP) .EQ. 1, "GetIndex: repeated value")
CALL OK(GetIndex(obj, 3.9_DFP) .EQ. 0, "GetIndex: no entry within tol")

! Test 2: vector of values, first match within tol, 0 if not found
CALL OK(ALL(GetIndex(obj, [4.0_DFP, 9.0_DFP, 1.5_DFP]) .EQ. &
            [4, 0, 1]), "GetIndex: vector of values")

! Test 3: vector of values with a user tolerance
CALL OK(ALL(GetIndex(obj, [2.6_DFP, 3.0_DFP], tol=0.2_DFP) .EQ. &
            [2, 0]), "GetIndex: vector of values with tol")

! Test 4: empty vector of values gives an empty result
BLOCK
  REAL(DFP) :: novalue(0)
  INTEGER(I4B), ALLOCATABLE :: ans(:)
  ans = GetIndex(obj, novalue)
  CALL OK(SIZE(ans) .EQ. 0, "GetIndex: empty vector of values")
END BLOCK

END PROGRAM main
