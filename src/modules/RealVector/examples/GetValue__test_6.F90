!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing GetValue_ for entries chosen by index or by range
!
! GetValue_ does not allocate VALUE. It writes tsize entries.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: GetValue_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(RealVector_) :: obj
REAL(DFP) :: ans(10)
INTEGER(I4B) :: tsize

obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]

! Test 1: entries chosen by index, repeated index allowed
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=obj, nodenum=[5, 2, 2], VALUE=ans, tsize=tsize)
  CALL OK(tsize .EQ. 3, "GetValue_: nodenum, tsize")
  CALL OK(ALL(ABS(ans(1:3) - [5.0_DFP, 2.0_DFP, 2.0_DFP]) .LT. tol), &
          "GetValue_: nodenum, values")
END BLOCK

! Test 2: strided range
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=obj, istart=1, iend=5, stride=2, VALUE=ans, &
                 tsize=tsize)
  CALL OK(tsize .EQ. 3, "GetValue_: range, stride 2, tsize")
  CALL OK(ALL(ABS(ans(1:3) - [1.0_DFP, 3.0_DFP, 5.0_DFP]) .LT. tol), &
          "GetValue_: range, stride 2, values")
END BLOCK

! Test 3: contiguous range
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=obj, istart=2, iend=4, stride=1, VALUE=ans, &
                 tsize=tsize)
  CALL OK(tsize .EQ. 3, "GetValue_: range, stride 1, tsize")
  CALL OK(ALL(ABS(ans(1:3) - [2.0_DFP, 3.0_DFP, 4.0_DFP]) .LT. tol), &
          "GetValue_: range, stride 1, values")
END BLOCK

! Test 4: strided range into a strided range of VALUE
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=obj, istart=1, iend=5, stride=2, VALUE=ans, &
                 tsize=tsize, istart_value=2, iend_value=6, &
                 stride_value=2)
  CALL OK(tsize .EQ. 3, "GetValue_: range to range, tsize")
  CALL OK(ALL(ABS(ans(2:6:2) - [1.0_DFP, 3.0_DFP, 5.0_DFP]) .LT. tol), &
          "GetValue_: range to range, values")
  CALL OK(ALL(ABS(ans(1:7:2)) .LT. tol), &
          "GetValue_: range to range, other entries unchanged")
END BLOCK

! Test 5: negative stride reverses the order
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=obj, istart=5, iend=1, stride=-2, VALUE=ans, &
                 tsize=tsize)
  CALL OK(tsize .EQ. 3, "GetValue_: negative stride, tsize")
  CALL OK(ALL(ABS(ans(1:3) - [5.0_DFP, 3.0_DFP, 1.0_DFP]) .LT. tol), &
          "GetValue_: negative stride, values")
END BLOCK

DEALLOCATE (obj%val)

END PROGRAM main
