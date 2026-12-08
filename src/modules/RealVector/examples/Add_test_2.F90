!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Add on selected entries given by nodenum

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: Add
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj

! Test 1: one entry, scalar VALUE
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
  CALL Add(obj=obj, nodenum=2_I4B, VALUE=3.0_DFP, scale=2.0_DFP)
  CALL OK(ALL(obj%val .EQ. [1.0_DFP, 8.0_DFP, 3.0_DFP, 4.0_DFP]), &
          "Add: one entry")
END BLOCK

! Test 2: several entries, one scalar VALUE for all of them
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
  CALL Add(obj=obj, nodenum=[1_I4B, 3_I4B], VALUE=1.0_DFP, &
           scale=-1.0_DFP)
  CALL OK(ALL(obj%val .EQ. [0.0_DFP, 2.0_DFP, 2.0_DFP, 4.0_DFP]), &
          "Add: several entries, scalar VALUE")
END BLOCK

! Test 3: several entries, one VALUE per entry
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
  CALL Add(obj=obj, nodenum=[4_I4B, 2_I4B], &
           VALUE=[10.0_DFP, 20.0_DFP], scale=1.0_DFP)
  CALL OK(ALL(obj%val .EQ. [1.0_DFP, 22.0_DFP, 3.0_DFP, 14.0_DFP]), &
          "Add: several entries, array VALUE")
END BLOCK

! Test 4: an array VALUE of size 1 is added to every selected entry
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
  CALL Add(obj=obj, nodenum=[1_I4B, 2_I4B, 4_I4B], VALUE=[5.0_DFP], &
           scale=1.0_DFP)
  CALL OK(ALL(obj%val .EQ. [6.0_DFP, 7.0_DFP, 3.0_DFP, 9.0_DFP]), &
          "Add: array VALUE of size 1")
END BLOCK

DEALLOCATE (obj%val)
END PROGRAM main
