!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing ShallowCopy when X%val is not allocated
!
! An unallocated X%val counts as size 0. Y gets size 0, or the size
! of the allocated items only.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: ShallowCopy
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: obj_ShallowCopy2, RealVector_ from an empty RealVector_
BLOCK
  TYPE(RealVector_) :: y, x
  y%val = [1.0_DFP, 2.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(ALLOCATED(y%val), "ShallowCopy2: empty X, allocated")
  CALL OK(SIZE(y%val) .EQ. 0, "ShallowCopy2: empty X, size 0")
END BLOCK

! Test 2: obj_ShallowCopy3, array with an empty item
BLOCK
  TYPE(RealVector_), ALLOCATABLE :: y(:)
  TYPE(RealVector_) :: x(2)
  x(1)%val = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(SIZE(y) .EQ. 2, "ShallowCopy3: empty item, size of Y")
  CALL OK(SIZE(y(1)%val) .EQ. 3, "ShallowCopy3: empty item, Y(1)")
  CALL OK(SIZE(y(2)%val) .EQ. 0, "ShallowCopy3: empty item, Y(2)")
END BLOCK

! Test 3: obj_ShallowCopy4, total size skips the empty item
BLOCK
  TYPE(RealVector_) :: y
  TYPE(RealVector_) :: x(2)
  x(2)%val = [1.0_DFP, 2.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(SIZE(y%val) .EQ. 2, "ShallowCopy4: empty item, size")
END BLOCK

! Test 4: obj_ShallowCopy6b, real array from an empty RealVector_
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:)
  TYPE(RealVector_) :: x
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(ALLOCATED(y), "ShallowCopy6: empty X, allocated")
  CALL OK(SIZE(y) .EQ. 0, "ShallowCopy6: empty X, size 0")
END BLOCK

END PROGRAM main
