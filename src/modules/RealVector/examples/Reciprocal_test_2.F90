!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing Reciprocal when obj1 is not allocated or too short
!
! Reciprocal takes the size of obj1 from obj2. It allocates obj1 when
! obj1 is not allocated, or when its size differs from the size of
! obj2. A new obj1 is set to zero, so skipped entries are zero.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: RealVector
USE RealVector_Method, ONLY: Reciprocal
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: obj1 is not allocated
BLOCK
  TYPE(RealVector_) :: obj1, obj2
  obj2 = RealVector([2.0_DFP, 4.0_DFP])
  CALL Reciprocal(obj1, obj2)
  CALL OK(ALLOCATED(obj1%val), "Reciprocal: unallocated obj1, allocated")
  IF (ALLOCATED(obj1%val)) THEN
    CALL OK(SIZE(obj1%val) .EQ. 2, "Reciprocal: unallocated obj1, size")
    IF (SIZE(obj1%val) .EQ. 2) THEN
      CALL OK(ALL(ABS(obj1%val - [0.5_DFP, 0.25_DFP]) .LT. tol), &
              "Reciprocal: unallocated obj1, values")
    END IF
  END IF
END BLOCK

! Test 2: obj1 is shorter than obj2, with the zero check
BLOCK
  TYPE(RealVector_) :: obj1, obj2
  obj1 = RealVector(1_I4B)
  obj2 = RealVector([0.0_DFP, 4.0_DFP, 0.5_DFP])
  CALL Reciprocal(obj1, obj2, check_divide_by_zero=.TRUE.)
  CALL OK(SIZE(obj1%val) .EQ. 3, "Reciprocal: short obj1, size")
  IF (SIZE(obj1%val) .EQ. 3) THEN
    CALL OK(ALL(ABS(obj1%val - [0.0_DFP, 0.25_DFP, 2.0_DFP]) .LT. tol), &
            "Reciprocal: short obj1, values")
  END IF
END BLOCK

END PROGRAM main
