!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Add on the whole vector (scalar, array, RealVector_)

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: Add
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj

! Test 1: obj = obj + scale * scalar adds to every entry
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL Add(obj=obj, VALUE=1.0_DFP, scale=2.0_DFP)
  CALL OK(ALL(obj%val .EQ. [3.0_DFP, 4.0_DFP, 5.0_DFP]), &
          "Add: scalar VALUE")
END BLOCK

! Test 2: a negative scale subtracts
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL Add(obj=obj, VALUE=0.5_DFP, scale=-2.0_DFP)
  CALL OK(ALL(obj%val .EQ. [0.0_DFP, 1.0_DFP, 2.0_DFP]), &
          "Add: scalar VALUE, negative scale")
END BLOCK

! Test 3: obj = obj + scale * VALUE(:) with SIZE(VALUE) = SIZE(obj)
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL Add(obj=obj, VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP], scale=0.5_DFP)
  CALL OK(ALL(obj%val .EQ. [1.5_DFP, 3.0_DFP, 4.5_DFP]), &
          "Add: array VALUE")
END BLOCK

! Test 4: scale = 0 leaves obj unchanged
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL Add(obj=obj, VALUE=[9.0_DFP, 9.0_DFP, 9.0_DFP], scale=0.0_DFP)
  CALL OK(ALL(obj%val .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP]), &
          "Add: array VALUE, zero scale")
END BLOCK

! Test 5: obj = obj + scale * VALUE%val with a RealVector_ VALUE
BLOCK
  TYPE(RealVector_) :: other
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  other%val = [10.0_DFP, 20.0_DFP, 30.0_DFP]
  CALL Add(obj=obj, VALUE=other, scale=-1.0_DFP)
  CALL OK(ALL(obj%val .EQ. [-9.0_DFP, -18.0_DFP, -27.0_DFP]), &
          "Add: RealVector_ VALUE")
  CALL OK(ALL(other%val .EQ. [10.0_DFP, 20.0_DFP, 30.0_DFP]), &
          "Add: RealVector_ VALUE is not changed")
END BLOCK

DEALLOCATE (obj%val)
END PROGRAM main
