!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing GetValue_ range to range with negative strides
!
! A negative stride reads obj backwards.
! A negative stride_value writes VALUE backwards from istart_value.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: GetValue_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(RealVector_) :: obj
REAL(DFP) :: ans(6)
INTEGER(I4B) :: tsize

obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]

! Test 1: negative stride on obj, positive stride on VALUE
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=obj, istart=5, iend=1, stride=-2, VALUE=ans, &
                 tsize=tsize, istart_value=1, iend_value=3, &
                 stride_value=1)
  CALL OK(tsize .EQ. 3, "GetValue_: negative stride, tsize")
  CALL OK(ALL(ABS(ans(1:3) - [5.0_DFP, 3.0_DFP, 1.0_DFP]) .LT. tol), &
          "GetValue_: negative stride, values")
  CALL OK(ALL(ABS(ans(4:6)) .LT. tol), &
          "GetValue_: negative stride, other entries unchanged")
END BLOCK

! Test 2: positive stride on obj, negative stride on VALUE
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=obj, istart=1, iend=3, stride=1, VALUE=ans, &
                 tsize=tsize, istart_value=5, iend_value=1, &
                 stride_value=-2)
  CALL OK(tsize .EQ. 3, "GetValue_: negative stride_value, tsize")
  CALL OK(ALL(ABS(ans(5:1:-2) - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "GetValue_: negative stride_value, values")
  CALL OK(ALL(ABS(ans(2:6:2)) .LT. tol), &
          "GetValue_: negative stride_value, other entries unchanged")
END BLOCK

! Test 3: negative strides on both sides
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=obj, istart=6, iend=4, stride=-1, VALUE=ans, &
                 tsize=tsize, istart_value=6, iend_value=2, &
                 stride_value=-2)
  CALL OK(tsize .EQ. 3, "GetValue_: both negative, tsize")
  CALL OK(ALL(ABS(ans(6:2:-2) - [6.0_DFP, 5.0_DFP, 4.0_DFP]) .LT. tol), &
          "GetValue_: both negative, values")
END BLOCK

! Test 4: empty range
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=obj, istart=3, iend=1, stride=1, VALUE=ans, &
                 tsize=tsize, istart_value=1, iend_value=1, &
                 stride_value=1)
  CALL OK(tsize .EQ. 0, "GetValue_: empty range, tsize")
  CALL OK(ALL(ABS(ans) .LT. tol), "GetValue_: empty range, unchanged")
END BLOCK

DEALLOCATE (obj%val)

END PROGRAM main
