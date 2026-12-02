!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing IsPresent for a scalar and a vector of values

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE RealVector_Method, ONLY: IsPresent
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj

obj = [1.5_DFP, 2.5_DFP, 4.0_DFP]

! Test 1: scalar value with the default tolerance
CALL OK(IsPresent(obj, 2.5_DFP), "IsPresent: scalar value present")
CALL OK(.NOT. IsPresent(obj, 2.6_DFP), &
        "IsPresent: scalar value absent")

! Test 2: scalar value with a user tolerance
CALL OK(IsPresent(obj, 2.6_DFP, tol=0.2_DFP), &
        "IsPresent: scalar value with tol")

! Test 3: vector of values
CALL OK(ALL(IsPresent(obj, [4.0_DFP, 9.0_DFP, 1.5_DFP]) .EQV. &
            [.TRUE., .FALSE., .TRUE.]), "IsPresent: vector of values")

! Test 4: vector of values with a user tolerance
CALL OK(ALL(IsPresent(obj, [3.9_DFP, 3.0_DFP], tol=0.2_DFP) .EQV. &
            [.TRUE., .FALSE.]), "IsPresent: vector of values with tol")

! Test 5: empty vector of values gives an empty result
BLOCK
  REAL(DFP) :: novalue(0)
  LOGICAL(LGT), ALLOCATABLE :: ans(:)
  ans = IsPresent(obj, novalue)
  CALL OK(SIZE(ans) .EQ. 0, "IsPresent: empty vector of values")
END BLOCK

END PROGRAM main
