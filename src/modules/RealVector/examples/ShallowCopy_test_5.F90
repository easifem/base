!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing ShallowCopy(Y, X) for RealVector_ Y and real array X
!
! ShallowCopy allocates `Y%val` with the size of `X`. Every entry of
! `Y%val` is zero afterwards.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: ShallowCopy
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: an empty Y gets the size of X
BLOCK
  TYPE(RealVector_) :: y
  REAL(DFP) :: x(4)
  x = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(SIZE(y%val) .EQ. 4, "ShallowCopy: empty Y, size")
  CALL OK(ALL(y%val .EQ. 0.0_DFP), "ShallowCopy: empty Y, zeros")
END BLOCK

! Test 2: a larger Y is shrunk to the size of X
BLOCK
  TYPE(RealVector_) :: y
  REAL(DFP) :: x(1)
  y%val = [9.0_DFP, 9.0_DFP, 9.0_DFP]
  x = [1.0_DFP]
  CALL ShallowCopy(Y=y, X=x)
  CALL OK(SIZE(y%val) .EQ. 1, "ShallowCopy: larger Y, size")
  CALL OK(y%val(1) .EQ. 0.0_DFP, "ShallowCopy: larger Y, zero")
END BLOCK

END PROGRAM main
