!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing val(:) = obj for a real array
!
! `val = obj` copies the values of `obj` into the allocatable real
! array `val`. The size of `val` becomes the size of `obj`.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: copy into an unallocated val
BLOCK
  TYPE(RealVector_) :: obj
  REAL(DFP), ALLOCATABLE :: val(:)
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  val = obj
  CALL OK(ALLOCATED(val), "val = obj: allocated")
  CALL OK(SIZE(val) .EQ. 3, "val = obj: size")
  CALL OK(ALL(ABS(val - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "val = obj: values")
END BLOCK

! Test 2: a larger val is shrunk to the size of obj
BLOCK
  TYPE(RealVector_) :: obj
  REAL(DFP), ALLOCATABLE :: val(:)
  ALLOCATE (val(10))
  val = 9.0_DFP
  obj%val = [4.0_DFP, 5.0_DFP]
  val = obj
  CALL OK(SIZE(val) .EQ. 2, "val = obj: larger val, size")
  CALL OK(ALL(ABS(val - [4.0_DFP, 5.0_DFP]) .LT. tol), &
          "val = obj: larger val, values")
END BLOCK

! Test 3: obj with zero entries gives a zero-size val
BLOCK
  TYPE(RealVector_) :: obj
  REAL(DFP), ALLOCATABLE :: val(:)
  ALLOCATE (obj%val(0))
  val = [1.0_DFP, 2.0_DFP]
  val = obj
  CALL OK(SIZE(val) .EQ. 0, "val = obj: zero-size, size")
END BLOCK

END PROGRAM main
