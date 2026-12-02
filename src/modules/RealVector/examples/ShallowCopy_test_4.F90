!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing ShallowCopy(Y, X) for RealVector_ Y and X(:)
!
! ShallowCopy allocates `Y%val` with the total size of all `X(i)%val`.
! Every entry of `Y%val` is zero afterwards.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: ShallowCopy
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Y%val gets the total size of X
BLOCK
  TYPE(RealVector_) :: y
  TYPE(RealVector_) :: x(3)
  x(1)%val = [1.0_DFP, 2.0_DFP]
  x(2)%val = [3.0_DFP]
  x(3)%val = [4.0_DFP, 5.0_DFP, 6.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(SIZE(y%val) .EQ. 6, "ShallowCopy: total size")
  CALL OK(ALL(y%val .EQ. 0.0_DFP), "ShallowCopy: zeros")
END BLOCK

! Test 2: a larger Y is shrunk to the total size of X
BLOCK
  TYPE(RealVector_) :: y
  TYPE(RealVector_) :: x(2)
  y%val = [9.0_DFP, 9.0_DFP, 9.0_DFP, 9.0_DFP, 9.0_DFP]
  x(1)%val = [1.0_DFP]
  x(2)%val = [2.0_DFP, 3.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(SIZE(y%val) .EQ. 3, "ShallowCopy: larger Y, size")
  CALL OK(ALL(y%val .EQ. 0.0_DFP), "ShallowCopy: larger Y, zeros")
END BLOCK

! Test 3: an empty X(:) gives Y%val of size zero
BLOCK
  TYPE(RealVector_) :: y
  TYPE(RealVector_) :: x(0)
  y%val = [9.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(SIZE(y%val) .EQ. 0, "ShallowCopy: empty X, size")
END BLOCK

END PROGRAM main
