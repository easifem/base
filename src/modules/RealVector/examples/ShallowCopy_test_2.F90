!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing ShallowCopy(Y, X) for RealVector_ Y and X
!
! ShallowCopy allocates `Y%val` with the size of `X%val`. It does not
! copy the values: every entry of `Y%val` is zero afterwards.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: ShallowCopy
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: an empty Y gets the size of X, filled with zeros
BLOCK
  TYPE(RealVector_) :: y, x
  x%val = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(ALLOCATED(y%val), "ShallowCopy: empty Y, allocated")
  CALL OK(SIZE(y%val) .EQ. 3, "ShallowCopy: empty Y, size")
  CALL OK(ALL(y%val .EQ. 0.0_DFP), "ShallowCopy: empty Y, zeros")
END BLOCK

! Test 2: a larger Y is shrunk to the size of X
BLOCK
  TYPE(RealVector_) :: y, x
  y%val = [5.0_DFP, 6.0_DFP, 7.0_DFP, 8.0_DFP]
  x%val = [1.0_DFP, 2.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(SIZE(y%val) .EQ. 2, "ShallowCopy: larger Y, size")
  CALL OK(ALL(y%val .EQ. 0.0_DFP), "ShallowCopy: larger Y, zeros")
END BLOCK

! Test 3: X is not changed
BLOCK
  TYPE(RealVector_) :: y, x
  x%val = [1.0_DFP, 2.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(ALL(x%val .EQ. [1.0_DFP, 2.0_DFP]), &
          "ShallowCopy: X is not changed")
END BLOCK

END PROGRAM main
