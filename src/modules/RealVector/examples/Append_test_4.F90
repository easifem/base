!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing Append with a RealVector_ whose val is not allocated

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: Append
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj, other

! Test 1: appending an unallocated vector leaves obj unchanged
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP]
  CALL Append(obj, other)
  CALL OK(SIZE(obj%val) .EQ. 2, "Append: size is unchanged")
  CALL OK(ALL(obj%val .EQ. [1.0_DFP, 2.0_DFP]), &
          "Append: values are unchanged")
END BLOCK

DEALLOCATE (obj%val)
END PROGRAM main
