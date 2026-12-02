!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing ShallowCopy(Y, X) for RealVector_ arrays Y(:), X(:)
!
! ShallowCopy allocates `Y` with the size of `X`. Then each `Y(i)%val`
! gets the size of `X(i)%val`, filled with zeros.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: ShallowCopy
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: an unallocated Y gets the structure of X
BLOCK
  TYPE(RealVector_), ALLOCATABLE :: y(:)
  TYPE(RealVector_) :: x(2)
  x(1)%val = [1.0_DFP, 2.0_DFP]
  x(2)%val = [3.0_DFP, 4.0_DFP, 5.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(SIZE(y) .EQ. 2, "ShallowCopy: unallocated Y, size of Y")
  CALL OK(SIZE(y(1)%val) .EQ. 2, "ShallowCopy: unallocated Y, Y(1)")
  CALL OK(SIZE(y(2)%val) .EQ. 3, "ShallowCopy: unallocated Y, Y(2)")
  CALL OK(ALL(y(2)%val .EQ. 0.0_DFP), &
          "ShallowCopy: unallocated Y, zeros")
END BLOCK

! Test 2: a Y of another size is reallocated to the size of X
BLOCK
  TYPE(RealVector_), ALLOCATABLE :: y(:)
  TYPE(RealVector_) :: x(2)
  ALLOCATE (y(3))
  y(1)%val = [9.0_DFP]
  x(1)%val = [1.0_DFP, 2.0_DFP]
  x(2)%val = [3.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(SIZE(y) .EQ. 2, "ShallowCopy: other size Y, size of Y")
  CALL OK(SIZE(y(1)%val) .EQ. 2, "ShallowCopy: other size Y, Y(1)")
  CALL OK(SIZE(y(2)%val) .EQ. 1, "ShallowCopy: other size Y, Y(2)")
END BLOCK

! Test 3: a Y of the same size keeps its entries, which are resized
BLOCK
  TYPE(RealVector_), ALLOCATABLE :: y(:)
  TYPE(RealVector_) :: x(2)
  ALLOCATE (y(2))
  y(1)%val = [9.0_DFP, 9.0_DFP, 9.0_DFP]
  y(2)%val = [9.0_DFP]
  x(1)%val = [1.0_DFP]
  x(2)%val = [3.0_DFP, 4.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(SIZE(y(1)%val) .EQ. 1, "ShallowCopy: same size Y, Y(1)")
  CALL OK(SIZE(y(2)%val) .EQ. 2, "ShallowCopy: same size Y, Y(2)")
  CALL OK(ALL(y(1)%val .EQ. 0.0_DFP), "ShallowCopy: same size Y, zeros")
END BLOCK

END PROGRAM main
