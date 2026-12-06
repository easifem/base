!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing Get and Get_ with positions outside 1:Size(obj)
!
! A position outside 1:Size(obj) gives 0, in debug and release builds.
! Here obj%val(3) holds 30, but tsize is 2, so position 3 is outside.

PROGRAM main
USE BaseType, ONLY: IntVector_
USE BaseType, ONLY: TypeIntVector
USE GlobalData, ONLY: I4B
USE IntVector_Method, ONLY: ASSIGNMENT(=)
USE IntVector_Method, ONLY: Get
USE IntVector_Method, ONLY: Get_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IntVector_) :: obj, vec(2), ans
INTEGER(I4B), ALLOCATABLE :: arr(:)
INTEGER(I4B) :: buf(4), tsize

obj = [10_I4B, 20_I4B, 30_I4B]
obj%tsize = 2
vec(1) = obj
vec(2) = [40_I4B, 50_I4B, 60_I4B]

! Test 1: positions, IntVector_ result
ans = Get(obj, [1_I4B, 3_I4B, 0_I4B], TypeIntVector)
CALL OK(ALL(ans%val(1:3) .EQ. [10, 0, 0]), "Get: indx, IntVector_")

! Test 2: positions, array result
arr = Get(obj, [3_I4B, 2_I4B, -1_I4B], 1_I4B)
CALL OK(ALL(arr .EQ. [0, 20, 0]), "Get: indx, array")

! Test 3: triplet that runs past both ends
ans = Get(obj, 3_I4B, 0_I4B, -1_I4B, TypeIntVector)
CALL OK(ALL(ans%val(1:4) .EQ. [0, 20, 10, 0]), "Get: 3:0:-1, IntVector_")
arr = Get(obj, 3_I4B, 0_I4B, -1_I4B, 1_I4B)
CALL OK(ALL(arr .EQ. [0, 20, 10, 0]), "Get: 3:0:-1, array")

! Test 4: vector of IntVector_
arr = Get(vec, [3_I4B, 0_I4B], 1_I4B)
CALL OK(ALL(arr .EQ. [0, 0, 60, 0]), "Get: vector obj, indx, array")
arr = Get(vec, 0_I4B, 3_I4B, 3_I4B, 1_I4B)
CALL OK(ALL(arr .EQ. [0, 0, 0, 60]), "Get: vector obj, 0:3:3, array")

! Test 5: scalar position
CALL OK(Get(obj, 0_I4B, 1_I4B) .EQ. 0, "Get: indx = 0")
CALL OK(Get(obj, 3_I4B, 1_I4B) .EQ. 0, "Get: indx = 3")

! Test 6: Get_ into IntVector_ and into an array
CALL Get_(obj, [3_I4B, 1_I4B, 0_I4B], ans)
CALL OK(ALL(ans%val(1:3) .EQ. [0, 10, 0]), "Get_: indx, IntVector_")
buf = -1
CALL Get_(obj, [3_I4B, 1_I4B, 0_I4B], buf, tsize)
CALL OK(ALL(buf .EQ. [0, 10, 0, -1]), "Get_: indx, array")

END PROGRAM main
