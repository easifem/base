!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Get with an integer dataType for a vector of RealVector_

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE RealVector_Method, ONLY: Get
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj(2)
INTEGER(I4B), ALLOCATABLE :: ans(:)

obj(1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
obj(2) = [4.0_DFP, 5.0_DFP, 6.0_DFP]

! Test 1: all entries, obj(1) first then obj(2)
ans = Get(obj=obj, dataType=1_I4B)
CALL OK(ALL(ans .EQ. [1, 2, 3, 4, 5, 6]), &
        "Get: vector of obj, all entries as integer")

! Test 2: entries nodenum of each obj(i)
ans = Get(obj=obj, nodenum=[3, 1], dataType=1_I4B)
CALL OK(ALL(ans .EQ. [3, 1, 6, 4]), &
        "Get: vector of obj, nodenum as integer")

! Test 3: entries istart:iend:stride of each obj(i)
ans = Get(obj=obj, istart=1, iend=3, stride=2, dataType=1_I4B)
CALL OK(ALL(ans .EQ. [1, 3, 4, 6]), &
        "Get: vector of obj, istart:iend:stride as integer")

! Test 4: obj(i) of different sizes
BLOCK
  TYPE(RealVector_) :: obj2(2)
  obj2(1) = [7.0_DFP]
  obj2(2) = [8.0_DFP, 9.0_DFP]
  ans = Get(obj=obj2, dataType=1_I4B)
  CALL OK(ALL(ans .EQ. [7, 8, 9]), &
          "Get: vector of obj with different sizes as integer")
END BLOCK

END PROGRAM main
