!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing Set of a strided range with a negative stride
! (obj_Set6, obj_Set7 and obj_Set32)
!
! A negative stride must give the same result as the array section
! obj%val(istart:iend:stride).

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: DEALLOCATE
USE RealVector_Method, ONLY: Initiate
USE RealVector_Method, ONLY: Set
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(RealVector_) :: obj

CALL Initiate(obj, 10_I4B)

! Test 1: obj_Set6, obj(9:3:-3) = 7
BLOCK
  REAL(DFP) :: expected(10)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected(9:3:-3) = 7.0_DFP
  CALL Set(obj, istart=9_I4B, iend=3_I4B, stride=-3_I4B, VALUE=7.0_DFP)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set6: negative stride")
END BLOCK

! Test 2: obj_Set6, empty range changes nothing
BLOCK
  CALL Set(obj, 0.0_DFP)
  CALL Set(obj, istart=3_I4B, iend=9_I4B, stride=-1_I4B, VALUE=7.0_DFP)
  CALL OK(ALL(ABS(obj%val) .LT. tol), "Set6: empty range")
END BLOCK

! Test 3: obj_Set7, obj(10:6:-2) = [10, 20, 30]
BLOCK
  REAL(DFP) :: expected(10)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected(10:6:-2) = [10.0_DFP, 20.0_DFP, 30.0_DFP]
  CALL Set(obj, istart=10_I4B, iend=6_I4B, stride=-2_I4B, &
           VALUE=[10.0_DFP, 20.0_DFP, 30.0_DFP])
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set7: negative stride")
END BLOCK

! Test 4: obj_Set32, obj(8:2:-3) = VALUE(1:5:2)
BLOCK
  REAL(DFP) :: expected(10), v(10)
  INTEGER(I4B) :: ii
  CALL Set(obj, 0.0_DFP)
  v = [(REAL(ii, DFP), ii=1, 10)]
  expected = 0.0_DFP
  expected(8:2:-3) = v(1:5:2)
  CALL Set(obj, istart=8_I4B, iend=2_I4B, stride=-3_I4B, VALUE=v, &
           istart_value=1_I4B, iend_value=5_I4B, stride_value=2_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set32: negative stride")
END BLOCK

! Test 5: obj_Set32, obj(1:3) = VALUE(10:6:-2)
BLOCK
  REAL(DFP) :: expected(10), v(10)
  INTEGER(I4B) :: ii
  CALL Set(obj, 0.0_DFP)
  v = [(REAL(ii, DFP), ii=1, 10)]
  expected = 0.0_DFP
  expected(1:3) = v(10:6:-2)
  CALL Set(obj, istart=1_I4B, iend=3_I4B, stride=1_I4B, VALUE=v, &
           istart_value=10_I4B, iend_value=6_I4B, stride_value=-2_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set32: negative stride_value")
END BLOCK

CALL DEALLOCATE(obj)
END PROGRAM main
