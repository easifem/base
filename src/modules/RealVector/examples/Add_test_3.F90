!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Add on a range istart:iend:stride of entries

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: Add
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj

! Test 1: scalar VALUE added to obj(1:5:2)
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]
  CALL Add(obj=obj, istart=1_I4B, iend=5_I4B, stride=2_I4B, &
           VALUE=10.0_DFP, scale=1.0_DFP)
  CALL OK(ALL(obj%val .EQ. [11.0_DFP, 2.0_DFP, 13.0_DFP, 4.0_DFP, &
                            15.0_DFP, 6.0_DFP]), &
          "Add: range, scalar VALUE")
END BLOCK

! Test 2: an empty range (iend < istart, stride > 0) changes nothing
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]
  CALL Add(obj=obj, istart=4_I4B, iend=2_I4B, stride=1_I4B, &
           VALUE=10.0_DFP, scale=1.0_DFP)
  CALL OK(ALL(obj%val .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, &
                            5.0_DFP, 6.0_DFP]), &
          "Add: empty range, scalar VALUE")
END BLOCK

! Test 3: array VALUE added to obj(2:6:2)
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]
  CALL Add(obj=obj, istart=2_I4B, iend=6_I4B, stride=2_I4B, &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP], scale=2.0_DFP)
  CALL OK(ALL(obj%val .EQ. [1.0_DFP, 4.0_DFP, 3.0_DFP, 8.0_DFP, &
                            5.0_DFP, 12.0_DFP]), &
          "Add: range, array VALUE")
END BLOCK

! Test 4: VALUE(2:6:2) added to obj(1:5:2)
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]
  CALL Add(obj=obj, istart=1_I4B, iend=5_I4B, stride=2_I4B, &
           VALUE=[10.0_DFP, 20.0_DFP, 30.0_DFP, 40.0_DFP, 50.0_DFP, &
                  60.0_DFP], &
           istart_value=2_I4B, iend_value=6_I4B, stride_value=2_I4B, &
           scale=1.0_DFP)
  CALL OK(ALL(obj%val .EQ. [21.0_DFP, 2.0_DFP, 43.0_DFP, 4.0_DFP, &
                            65.0_DFP, 6.0_DFP]), &
          "Add: range of obj and range of VALUE")
END BLOCK

DEALLOCATE (obj%val)
END PROGRAM main
