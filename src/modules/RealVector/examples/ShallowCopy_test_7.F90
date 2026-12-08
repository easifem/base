!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing ShallowCopy(Y, X) for real array Y and RealVector_ X(:)
!
! ShallowCopy allocates `Y` with the total size of all `X(i)%val`.
! Every entry of `Y` is zero afterwards. An entry of `X` with an
! unallocated `val` counts as size zero.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: ShallowCopy
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Y gets the total size of X
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:)
  TYPE(RealVector_) :: x(2)
  x(1)%val = [1.0_DFP, 2.0_DFP]
  x(2)%val = [3.0_DFP, 4.0_DFP, 5.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(SIZE(y) .EQ. 5, "ShallowCopy: total size")
  CALL OK(ALL(y .EQ. 0.0_DFP), "ShallowCopy: zeros")
END BLOCK

! Test 2: an entry of X with unallocated val counts as zero
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:)
  TYPE(RealVector_) :: x(3)
  x(1)%val = [1.0_DFP]
  x(3)%val = [2.0_DFP, 3.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(SIZE(y) .EQ. 3, "ShallowCopy: unallocated X(2), size")
END BLOCK

END PROGRAM main
