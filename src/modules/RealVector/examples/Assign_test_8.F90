!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing obj = objs(:) when an entry is not allocated
!
! An entry of `objs` whose `val` is not allocated counts as size 0.
! `obj` gets only the values of the allocated entries, in order.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: second entry not allocated
BLOCK
  TYPE(RealVector_) :: obj, objs(2)
  objs(1)%val = [1.0_DFP]
  obj = objs
  CALL OK(SIZE(obj%val) .EQ. 1, "obj = objs: empty last entry, size")
  CALL OK(obj%val(1) .EQ. 1.0_DFP, "obj = objs: empty last entry, value")
END BLOCK

! Test 2: middle entry not allocated
BLOCK
  TYPE(RealVector_) :: obj, objs(3)
  objs(1)%val = [1.0_DFP, 2.0_DFP]
  objs(3)%val = [3.0_DFP]
  obj = objs
  CALL OK(SIZE(obj%val) .EQ. 3, "obj = objs: empty middle entry, size")
  CALL OK(ALL(obj%val .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP]), &
          "obj = objs: empty middle entry, values")
END BLOCK

! Test 3: no entry allocated
BLOCK
  TYPE(RealVector_) :: obj, objs(2)
  obj = objs
  CALL OK(ALLOCATED(obj%val), "obj = objs: all empty, allocated")
  CALL OK(SIZE(obj%val) .EQ. 0, "obj = objs: all empty, size 0")
END BLOCK

END PROGRAM main
