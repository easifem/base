!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing val(:) = obj and val(:) = objs(:) for integer arrays
!
! `val = obj` and `val = objs` convert the real values to integers
! with `INT`, which truncates toward zero, and store them in the
! allocatable integer array `val`.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: val = obj truncates toward zero
BLOCK
  TYPE(RealVector_) :: obj
  INTEGER(I4B), ALLOCATABLE :: val(:)
  obj%val = [1.0_DFP, 2.7_DFP, -2.7_DFP, 0.4_DFP]
  val = obj
  CALL OK(SIZE(val) .EQ. 4, "int = obj: size")
  CALL OK(ALL(val .EQ. [1, 2, -2, 0]), "int = obj: values")
END BLOCK

! Test 2: val = obj shrinks a larger val
BLOCK
  TYPE(RealVector_) :: obj
  INTEGER(I4B), ALLOCATABLE :: val(:)
  ALLOCATE (val(10))
  val = 9
  obj%val = [3.0_DFP, 4.0_DFP]
  val = obj
  CALL OK(SIZE(val) .EQ. 2, "int = obj: larger val, size")
  CALL OK(ALL(val .EQ. [3, 4]), "int = obj: larger val, values")
END BLOCK

! Test 3: val = objs joins the entries in order
BLOCK
  TYPE(RealVector_) :: objs(2)
  INTEGER(I4B), ALLOCATABLE :: val(:)
  objs(1)%val = [1.0_DFP, 2.5_DFP]
  objs(2)%val = [-3.5_DFP]
  val = objs
  CALL OK(SIZE(val) .EQ. 3, "int = objs: size")
  CALL OK(ALL(val .EQ. [1, 2, -3]), "int = objs: values")
END BLOCK

! Test 4: val = objs with a zero-size entry
BLOCK
  TYPE(RealVector_) :: objs(2)
  INTEGER(I4B), ALLOCATABLE :: val(:)
  ALLOCATE (objs(1)%val(0))
  objs(2)%val = [7.0_DFP]
  val = objs
  CALL OK(SIZE(val) .EQ. 1, "int = objs: zero-size entry, size")
  CALL OK(val(1) .EQ. 7, "int = objs: zero-size entry, value")
END BLOCK

END PROGRAM main
