!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Get with an integer dataType for one RealVector_

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE RealVector_Method, ONLY: Get
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj, empty
INTEGER(I4B), ALLOCATABLE :: ans(:)

obj = [1.0_DFP, 2.7_DFP, 3.0_DFP, -4.7_DFP, 5.0_DFP]

! Test 1: all entries, converted with INT (truncation)
ans = Get(obj=obj, dataType=1_I4B)
CALL OK(ALL(ans .EQ. [1, 2, 3, -4, 5]), "Get: all entries as integer")

! Test 2: unallocated obj gives an empty result
ans = Get(obj=empty, dataType=1_I4B)
CALL OK(SIZE(ans) .EQ. 0, "Get: empty obj as integer")

! Test 3: selected entries
ans = Get(obj=obj, nodenum=[5, 1, 2], dataType=1_I4B)
CALL OK(ALL(ans .EQ. [5, 1, 2]), "Get: nodenum as integer")

! Test 4: entries istart:iend:stride
ans = Get(obj=obj, istart=1, iend=5, stride=2, dataType=1_I4B)
CALL OK(ALL(ans .EQ. [1, 3, 5]), "Get: istart:iend:stride as integer")

! Test 5: negative stride
ans = Get(obj=obj, istart=4, iend=2, stride=-1, dataType=1_I4B)
CALL OK(ALL(ans .EQ. [-4, 3, 2]), "Get: negative stride as integer")

END PROGRAM main
