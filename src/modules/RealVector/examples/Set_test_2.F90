!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Set of a strided range of a RealVector
! (obj_Set6, obj_Set7 and obj_Set32)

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

! Test 1: obj_Set6, obj(2:8:3) = 1
BLOCK
  REAL(DFP) :: expected(10)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected(2:8:3) = 1.0_DFP
  CALL Set(obj, istart=2_I4B, iend=8_I4B, stride=3_I4B, VALUE=1.0_DFP)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set6: range, scalar")
END BLOCK

! Test 2: obj_Set6, a range with one entry
BLOCK
  REAL(DFP) :: expected(10)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected(10) = 5.0_DFP
  CALL Set(obj, istart=10_I4B, iend=10_I4B, stride=1_I4B, &
           VALUE=5.0_DFP)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set6: one entry")
END BLOCK

! Test 3: obj_Set7, obj(1:5:2) = [10, 30, 50]
BLOCK
  REAL(DFP) :: expected(10)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected(1:5:2) = [10.0_DFP, 30.0_DFP, 50.0_DFP]
  CALL Set(obj, istart=1_I4B, iend=5_I4B, stride=2_I4B, &
           VALUE=[10.0_DFP, 30.0_DFP, 50.0_DFP])
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set7: range, vector")
END BLOCK

! Test 4: obj_Set32, obj(2:6:2) = VALUE(1:9:4)
BLOCK
  REAL(DFP) :: expected(10), v(10)
  INTEGER(I4B) :: ii
  CALL Set(obj, 0.0_DFP)
  v = [(REAL(ii, DFP), ii=1, 10)]
  expected = 0.0_DFP
  expected(2:6:2) = v(1:9:4)
  CALL Set(obj, istart=2_I4B, iend=6_I4B, stride=2_I4B, VALUE=v, &
           istart_value=1_I4B, iend_value=9_I4B, stride_value=4_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set32: range from range")
END BLOCK

CALL DEALLOCATE(obj)
END PROGRAM main
