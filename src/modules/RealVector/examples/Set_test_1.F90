!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Set of a RealVector by scalar, vector, index and
! RealVector values (obj_Set1 to obj_Set5 and obj_Set26)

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

CALL Initiate(obj, 5_I4B)

! Test 1: obj_Set1, set all entries to a scalar
BLOCK
  CALL Set(obj, 2.0_DFP)
  CALL OK(ALL(ABS(obj%val - 2.0_DFP) .LT. tol), "Set1: scalar")
END BLOCK

! Test 2: obj_Set2, set all entries from a vector of the same size
BLOCK
  REAL(DFP) :: expected(5)
  expected = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
  CALL Set(obj, expected)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set2: vector")
END BLOCK

! Test 3: obj_Set3, set one entry
BLOCK
  REAL(DFP) :: expected(5)
  expected = [1.0_DFP, 2.0_DFP, 9.0_DFP, 4.0_DFP, 5.0_DFP]
  CALL Set(obj, nodenum=3_I4B, VALUE=9.0_DFP)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set3: one entry")
END BLOCK

! Test 4: obj_Set4, set selected entries to a scalar
BLOCK
  REAL(DFP) :: expected(5)
  expected = [0.0_DFP, 2.0_DFP, 9.0_DFP, 4.0_DFP, 0.0_DFP]
  CALL Set(obj, nodenum=[1_I4B, 5_I4B], VALUE=0.0_DFP)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set4: selected entries, scalar")
END BLOCK

! Test 5: obj_Set5, set selected entries from a vector
BLOCK
  REAL(DFP) :: expected(5)
  expected = [0.0_DFP, 20.0_DFP, 9.0_DFP, 40.0_DFP, 0.0_DFP]
  CALL Set(obj, nodenum=[2_I4B, 4_I4B], VALUE=[20.0_DFP, 40.0_DFP])
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set5: selected entries, vector")
END BLOCK

! Test 6: obj_Set5, a VALUE of size 1 is used for all selected entries
BLOCK
  REAL(DFP) :: expected(5)
  expected = [7.0_DFP, 20.0_DFP, 7.0_DFP, 40.0_DFP, 0.0_DFP]
  CALL Set(obj, nodenum=[1_I4B, 3_I4B], VALUE=[7.0_DFP])
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set5: VALUE of size 1")
END BLOCK

! Test 7: obj_Set26, copy the values of another RealVector
BLOCK
  TYPE(RealVector_) :: obj2
  CALL Initiate(obj2, 5_I4B)
  CALL Set(obj2, obj)
  CALL OK(ALL(ABS(obj2%val - obj%val) .LT. tol), "Set26: RealVector")
  CALL DEALLOCATE(obj2)
END BLOCK

CALL DEALLOCATE(obj)
END PROGRAM main
