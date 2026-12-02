!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing ShallowCopy(Y, X) for real array Y and RealVector_ X
!
! ShallowCopy allocates `Y` with the size of `X%val`. Every entry of
! `Y` is zero afterwards.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: ShallowCopy
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: an unallocated Y gets the size of X
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:)
  TYPE(RealVector_) :: x
  x%val = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(SIZE(y) .EQ. 3, "ShallowCopy: unallocated Y, size")
  CALL OK(ALL(y .EQ. 0.0_DFP), "ShallowCopy: unallocated Y, zeros")
END BLOCK

! Test 2: a smaller Y is grown to the size of X
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:)
  TYPE(RealVector_) :: x
  y = [9.0_DFP]
  x%val = [1.0_DFP, 2.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(SIZE(y) .EQ. 2, "ShallowCopy: smaller Y, size")
  CALL OK(ALL(y .EQ. 0.0_DFP), "ShallowCopy: smaller Y, zeros")
END BLOCK

END PROGRAM main
