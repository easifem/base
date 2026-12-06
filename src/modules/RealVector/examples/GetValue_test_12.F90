!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing GetValue copy when VALUE does not have the size of obj
!
! GetValue(obj, VALUE) resizes VALUE%val to the size of obj%val.
! VALUE%val can be unallocated, smaller or larger than obj%val.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: GetValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(RealVector_) :: obj, ans

obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP]

! Test 1: VALUE%val is not allocated
BLOCK
  CALL GetValue(obj=obj, VALUE=ans)
  CALL OK(ALLOCATED(ans%val), "GetValue: copy, unallocated, allocated")
  CALL OK(SIZE(ans%val) .EQ. 3, "GetValue: copy, unallocated, size")
  CALL OK(ALL(ABS(ans%val - obj%val) .LT. tol), &
          "GetValue: copy, unallocated, values")
END BLOCK

! Test 2: VALUE%val is smaller than obj%val
BLOCK
  DEALLOCATE (ans%val)
  ALLOCATE (ans%val(1))
  ans%val = -1.0_DFP
  CALL GetValue(obj=obj, VALUE=ans)
  CALL OK(SIZE(ans%val) .EQ. 3, "GetValue: copy, smaller, size")
  CALL OK(ALL(ABS(ans%val - obj%val) .LT. tol), &
          "GetValue: copy, smaller, values")
END BLOCK

! Test 3: VALUE%val is larger than obj%val
BLOCK
  DEALLOCATE (ans%val)
  ALLOCATE (ans%val(5))
  ans%val = -1.0_DFP
  CALL GetValue(obj=obj, VALUE=ans)
  CALL OK(SIZE(ans%val) .EQ. 3, "GetValue: copy, larger, size")
  CALL OK(ALL(ABS(ans%val - obj%val) .LT. tol), &
          "GetValue: copy, larger, values")
END BLOCK

! Test 4: VALUE%val has the right size but lower bound 0
BLOCK
  DEALLOCATE (ans%val)
  ALLOCATE (ans%val(0:2))
  ans%val = -1.0_DFP
  CALL GetValue(obj=obj, VALUE=ans)
  CALL OK(LBOUND(ans%val, 1) .EQ. 1, "GetValue: copy, lower bound")
  CALL OK(ALL(ABS(ans%val - obj%val) .LT. tol), &
          "GetValue: copy, lower bound, values")
END BLOCK

DEALLOCATE (obj%val, ans%val)

END PROGRAM main
