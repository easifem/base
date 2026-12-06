!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing PDIV when obj is not allocated or has a wrong size
!
! PDIV takes the size of obj from obj1. It allocates obj when obj is
! not allocated, or when its size differs from the size of obj1. A new
! obj is set to zero, so entries skipped by the zero check are zero.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: PDIV
USE RealVector_Method, ONLY: RealVector
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: obj is not allocated
BLOCK
  TYPE(RealVector_) :: obj, obj1, obj2
  obj1 = RealVector([3.0_DFP, 8.0_DFP])
  obj2 = RealVector([3.0_DFP, 4.0_DFP])
  CALL PDIV(obj, obj1, obj2)
  CALL OK(ALLOCATED(obj%val), "PDIV: unallocated obj, allocated")
  IF (ALLOCATED(obj%val)) THEN
    CALL OK(SIZE(obj%val) .EQ. 2, "PDIV: unallocated obj, size")
    IF (SIZE(obj%val) .EQ. 2) THEN
      CALL OK(ALL(ABS(obj%val - [1.0_DFP, 2.0_DFP]) .LT. tol), &
              "PDIV: unallocated obj, values")
    END IF
  END IF
END BLOCK

! Test 2: obj is longer than obj1, with the zero check
BLOCK
  TYPE(RealVector_) :: obj, obj1, obj2
  obj = RealVector(5_I4B)
  obj1 = RealVector([3.0_DFP, 8.0_DFP])
  obj2 = RealVector([0.0_DFP, 4.0_DFP])
  CALL PDIV(obj, obj1, obj2, check_divide_by_zero=.TRUE.)
  CALL OK(SIZE(obj%val) .EQ. 2, "PDIV: longer obj, size")
  IF (SIZE(obj%val) .EQ. 2) THEN
    CALL OK(ALL(ABS(obj%val - [0.0_DFP, 2.0_DFP]) .LT. tol), &
            "PDIV: longer obj, values")
  END IF
END BLOCK

END PROGRAM main
