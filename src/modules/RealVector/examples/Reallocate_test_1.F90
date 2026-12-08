!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Reallocate of an array of RealVector_
!
! Reallocate sets the number of items of the array. It reallocates only
! when the size changes. It does not allocate the data of the items.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: Initiate
USE RealVector_Method, ONLY: Reallocate
USE RealVector_Method, ONLY: Size
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_), ALLOCATABLE :: obj(:)

! Test 1: Reallocate an unallocated array
BLOCK
  CALL Reallocate(obj, 3_I4B)
  CALL OK(SIZE(obj) .EQ. 3, "Reallocate: unallocated")
  CALL OK(.NOT. ALLOCATED(obj(1)%val), &
          "Reallocate: items are not allocated")
END BLOCK

! Test 2: the same size keeps the items
BLOCK
  CALL Initiate(obj=obj(2), tSize=2_I4B)
  obj(2)%val = [1.0_DFP, 2.0_DFP]
  CALL Reallocate(obj, 3_I4B)
  CALL OK(SIZE(obj) .EQ. 3, "Reallocate(same size): SIZE")
  CALL OK(Size(obj(2)) .EQ. 2, "Reallocate(same size): item kept")
  CALL OK(ALL(obj(2)%val .EQ. [1.0_DFP, 2.0_DFP]), &
          "Reallocate(same size): values kept")
END BLOCK

! Test 3: another size gives new, unallocated items
BLOCK
  CALL Reallocate(obj, 5_I4B)
  CALL OK(SIZE(obj) .EQ. 5, "Reallocate(new size): SIZE")
  CALL OK(.NOT. ALLOCATED(obj(2)%val), &
          "Reallocate(new size): items are new")
END BLOCK

END PROGRAM main
