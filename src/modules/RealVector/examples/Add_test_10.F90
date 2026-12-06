!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing Add on a range istart:iend:stride with negative stride

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: Add
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj
REAL(DFP), PARAMETER :: vals(6) = [10.0_DFP, 20.0_DFP, 30.0_DFP, &
                                   40.0_DFP, 50.0_DFP, 60.0_DFP]

! Test 1: scalar VALUE added to obj(5:1:-2)
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
  CALL Add(obj=obj, istart=5_I4B, iend=1_I4B, stride=-2_I4B, &
           VALUE=10.0_DFP, scale=1.0_DFP)
  CALL OK(ALL(obj%val .EQ. [11.0_DFP, 2.0_DFP, 13.0_DFP, 4.0_DFP, &
                            15.0_DFP]), &
          "Add: range, negative stride, scalar VALUE")
END BLOCK

! Test 2: scalar VALUE added to obj(5:2:-2), iend is not hit
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
  CALL Add(obj=obj, istart=5_I4B, iend=2_I4B, stride=-2_I4B, &
           VALUE=10.0_DFP, scale=1.0_DFP)
  CALL OK(ALL(obj%val .EQ. [1.0_DFP, 2.0_DFP, 13.0_DFP, 4.0_DFP, &
                            15.0_DFP]), &
          "Add: range, negative stride, iend not hit")
END BLOCK

! Test 3: array VALUE added to obj(5:1:-2), VALUE(1) goes to obj(5)
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
  CALL Add(obj=obj, istart=5_I4B, iend=1_I4B, stride=-2_I4B, &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP], scale=1.0_DFP)
  CALL OK(ALL(obj%val .EQ. [4.0_DFP, 2.0_DFP, 5.0_DFP, 4.0_DFP, &
                            6.0_DFP]), &
          "Add: range, negative stride, array VALUE")
END BLOCK

! Test 4: VALUE(2:6:2) added to obj(5:1:-2)
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
  CALL Add(obj=obj, istart=5_I4B, iend=1_I4B, stride=-2_I4B, &
           VALUE=vals, istart_value=2_I4B, iend_value=6_I4B, &
           stride_value=2_I4B, scale=1.0_DFP)
  CALL OK(ALL(obj%val .EQ. [61.0_DFP, 2.0_DFP, 43.0_DFP, 4.0_DFP, &
                            25.0_DFP]), &
          "Add: negative stride in obj")
END BLOCK

! Test 5: VALUE(6:2:-2) added to obj(1:5:2)
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
  CALL Add(obj=obj, istart=1_I4B, iend=5_I4B, stride=2_I4B, &
           VALUE=vals, istart_value=6_I4B, iend_value=2_I4B, &
           stride_value=-2_I4B, scale=1.0_DFP)
  CALL OK(ALL(obj%val .EQ. [61.0_DFP, 2.0_DFP, 43.0_DFP, 4.0_DFP, &
                            25.0_DFP]), &
          "Add: negative stride in VALUE")
END BLOCK

DEALLOCATE (obj%val)
END PROGRAM main
