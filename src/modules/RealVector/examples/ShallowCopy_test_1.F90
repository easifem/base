!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing ShallowCopy(Y, X) for real arrays Y and X
!
! ShallowCopy allocates `Y` with the size of `X`. It does not copy the
! values: every entry of `Y` is zero afterwards.

PROGRAM main
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: ShallowCopy
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: an unallocated Y gets the size of X, filled with zeros
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:)
  REAL(DFP) :: x(3)
  x = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(ALLOCATED(y), "ShallowCopy: unallocated Y, allocated")
  CALL OK(SIZE(y) .EQ. 3, "ShallowCopy: unallocated Y, size")
  CALL OK(ALL(y .EQ. 0.0_DFP), "ShallowCopy: unallocated Y, zeros")
END BLOCK

! Test 2: a larger Y is shrunk to the size of X
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:)
  REAL(DFP) :: x(2)
  y = [5.0_DFP, 6.0_DFP, 7.0_DFP, 8.0_DFP]
  x = [1.0_DFP, 2.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(SIZE(y) .EQ. 2, "ShallowCopy: larger Y, size")
  CALL OK(ALL(y .EQ. 0.0_DFP), "ShallowCopy: larger Y, zeros")
END BLOCK

! Test 3: a Y of the same size keeps its size, its values are zeroed
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:)
  REAL(DFP) :: x(2)
  y = [5.0_DFP, 6.0_DFP]
  x = [1.0_DFP, 2.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(SIZE(y) .EQ. 2, "ShallowCopy: same size Y, size")
  CALL OK(ALL(y .EQ. 0.0_DFP), "ShallowCopy: same size Y, zeros")
END BLOCK

! Test 4: an empty X gives an allocated Y of size zero
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:)
  REAL(DFP) :: x(0)
  y = [5.0_DFP, 6.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(ALLOCATED(y), "ShallowCopy: empty X, allocated")
  CALL OK(SIZE(y) .EQ. 0, "ShallowCopy: empty X, size")
END BLOCK

END PROGRAM main
