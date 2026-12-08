!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing GetValue for a strided range of a RealVector_
!
! GetValue(obj, VALUE, istart, iend, stride) should copy
! obj%val(istart:iend:stride) into the first entries of VALUE%val.
! VALUE%val must be allocated before the call. Here it is larger than
! needed, so only its first entries are checked.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: GetValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(RealVector_) :: obj, ans

obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]
ALLOCATE (ans%val(12))

! Test 1: every second entry
BLOCK
  ans%val = 0.0_DFP
  CALL GetValue(obj=obj, VALUE=ans, istart=1, iend=5, stride=2)
  CALL OK(ALL(ABS(ans%val(1:3) - [1.0_DFP, 3.0_DFP, 5.0_DFP]) .LT. tol), &
          "GetValue: istart=1, iend=5, stride=2")
END BLOCK

! Test 2: a contiguous range
BLOCK
  ans%val = 0.0_DFP
  CALL GetValue(obj=obj, VALUE=ans, istart=2, iend=4, stride=1)
  CALL OK(ALL(ABS(ans%val(1:3) - [2.0_DFP, 3.0_DFP, 4.0_DFP]) .LT. tol), &
          "GetValue: istart=2, iend=4, stride=1")
END BLOCK

! Test 3: a single entry
BLOCK
  ans%val = 0.0_DFP
  CALL GetValue(obj=obj, VALUE=ans, istart=6, iend=6, stride=1)
  CALL OK(ABS(ans%val(1) - 6.0_DFP) .LT. tol, &
          "GetValue: istart=iend=6")
END BLOCK

DEALLOCATE (obj%val, ans%val)

END PROGRAM main
