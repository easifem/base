!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing assignment from a RealVector_ whose val is not allocated
!
! A `RealVector_` whose `val` is not allocated counts as size 0.
! Assigning it gives an empty, allocated `lhs`. When entries are
! joined, such an entry adds nothing.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: obj1 = obj2, obj2%val not allocated
BLOCK
  TYPE(RealVector_) :: obj1, obj2
  obj1%val = [1.0_DFP, 2.0_DFP]
  obj1 = obj2
  CALL OK(ALLOCATED(obj1%val), "obj1 = obj2: empty obj2, allocated")
  CALL OK(SIZE(obj1%val) .EQ. 0, "obj1 = obj2: empty obj2, size 0")
END BLOCK

! Test 2: double precision array from an empty RealVector_
BLOCK
  TYPE(RealVector_) :: obj
  REAL(REAL64), ALLOCATABLE :: val(:)
  val = obj
  CALL OK(ALLOCATED(val), "real64 = obj: empty obj, allocated")
  CALL OK(SIZE(val) .EQ. 0, "real64 = obj: empty obj, size 0")
END BLOCK

! Test 3: single precision array from an empty RealVector_
BLOCK
  TYPE(RealVector_) :: obj
  REAL(REAL32), ALLOCATABLE :: val(:)
  val = obj
  CALL OK(ALLOCATED(val), "real32 = obj: empty obj, allocated")
  CALL OK(SIZE(val) .EQ. 0, "real32 = obj: empty obj, size 0")
END BLOCK

! Test 4: integer array from an empty RealVector_
BLOCK
  TYPE(RealVector_) :: obj
  INTEGER(I4B), ALLOCATABLE :: val(:)
  val = obj
  CALL OK(SIZE(val) .EQ. 0, "int = obj: empty obj, size 0")
END BLOCK

! Test 5: double precision array joined, middle entry not allocated
BLOCK
  TYPE(RealVector_) :: objs(3)
  REAL(REAL64), ALLOCATABLE :: val(:)
  objs(1)%val = [1.0_DFP]
  objs(3)%val = [2.0_DFP, 3.0_DFP]
  val = objs
  CALL OK(SIZE(val) .EQ. 3, "real64 = objs: empty entry, size")
  CALL OK(ALL(val .EQ. [1.0_REAL64, 2.0_REAL64, 3.0_REAL64]), &
          "real64 = objs: empty entry, values")
END BLOCK

! Test 6: single precision array joined, first entry not allocated
BLOCK
  TYPE(RealVector_) :: objs(2)
  REAL(REAL32), ALLOCATABLE :: val(:)
  objs(2)%val = [4.0_DFP]
  val = objs
  CALL OK(SIZE(val) .EQ. 1, "real32 = objs: empty entry, size")
  CALL OK(val(1) .EQ. 4.0_REAL32, "real32 = objs: empty entry, value")
END BLOCK

! Test 7: integer array joined, last entry not allocated
BLOCK
  TYPE(RealVector_) :: objs(2)
  INTEGER(I4B), ALLOCATABLE :: val(:)
  objs(1)%val = [5.0_DFP, 6.0_DFP]
  val = objs
  CALL OK(SIZE(val) .EQ. 2, "int = objs: empty entry, size")
  CALL OK(ALL(val .EQ. [5, 6]), "int = objs: empty entry, values")
END BLOCK

END PROGRAM main
