!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing GetValue that copies one RealVector_ into another
!
! VALUE%val must be allocated with the size of obj%val before the call.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: GetValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(RealVector_) :: obj, ans

obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]

! Test 1: copy into a vector of the same size
BLOCK
  ALLOCATE (ans%val(4))
  ans%val = 0.0_DFP
  CALL GetValue(obj=obj, VALUE=ans)
  CALL OK(SIZE(ans%val) .EQ. 4, "GetValue: copy, size")
  CALL OK(ALL(ABS(ans%val - obj%val) .LT. tol), "GetValue: copy, values")
END BLOCK

! Test 2: obj is not changed
BLOCK
  CALL OK(ALL(ABS(obj%val - [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]) &
              .LT. tol), "GetValue: copy, obj unchanged")
END BLOCK

DEALLOCATE (obj%val, ans%val)

END PROGRAM main
