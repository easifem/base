!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing PMUL when obj is not allocated or has a wrong size
!
! PMUL takes the size of obj from obj1. It allocates obj when obj is
! not allocated, or when its size differs from the size of obj1.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: PMUL
USE RealVector_Method, ONLY: RealVector
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: obj is not allocated
BLOCK
  TYPE(RealVector_) :: obj, obj1, obj2
  obj1 = RealVector([1.0_DFP, 2.0_DFP])
  obj2 = RealVector([3.0_DFP, 4.0_DFP])
  CALL PMUL(obj, obj1, obj2)
  CALL OK(ALLOCATED(obj%val), "PMUL: unallocated obj, allocated")
  IF (ALLOCATED(obj%val)) THEN
    CALL OK(SIZE(obj%val) .EQ. 2, "PMUL: unallocated obj, size")
    IF (SIZE(obj%val) .EQ. 2) THEN
      CALL OK(ALL(ABS(obj%val - [3.0_DFP, 8.0_DFP]) .LT. tol), &
              "PMUL: unallocated obj, values")
    END IF
  END IF
END BLOCK

! Test 2: obj is longer than obj1 and obj2
BLOCK
  TYPE(RealVector_) :: obj, obj1, obj2
  obj = RealVector(5_I4B)
  obj1 = RealVector([1.0_DFP, 2.0_DFP])
  obj2 = RealVector([3.0_DFP, 4.0_DFP])
  CALL PMUL(obj, obj1, obj2)
  CALL OK(SIZE(obj%val) .EQ. 2, "PMUL: longer obj, size")
  IF (SIZE(obj%val) .EQ. 2) THEN
    CALL OK(ALL(ABS(obj%val - [3.0_DFP, 8.0_DFP]) .LT. tol), &
            "PMUL: longer obj, values")
  END IF
END BLOCK

END PROGRAM main
