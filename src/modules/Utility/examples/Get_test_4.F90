!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Get an empty strided section of an integer vector

PROGRAM main
USE GlobalData, ONLY: I4B
USE IntegerUtility, ONLY: Get
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: val(6)
INTEGER(I4B), ALLOCATABLE :: ans(:)

val = [10_I4B, 20_I4B, 30_I4B, 40_I4B, 50_I4B, 60_I4B]

! Test 1: empty section shorter than one stride
ans = Get(val, 4_I4B, 3_I4B, 2_I4B)
CALL OK(SIZE(ans) .EQ. 0_I4B, "val(4:3:2) is empty")

! Test 2: the same with a negative stride
ans = Get(val, 3_I4B, 4_I4B, -2_I4B)
CALL OK(SIZE(ans) .EQ. 0_I4B, "val(3:4:-2) is empty")

! Test 3: empty section longer than one stride
ans = Get(val, 6_I4B, 1_I4B, 2_I4B)
CALL OK(SIZE(ans) .EQ. 0_I4B, "val(6:1:2) is empty")

! Test 4: sections that are not empty keep their size
ans = Get(val, 3_I4B, 3_I4B, 2_I4B)
CALL OK(SIZE(ans) .EQ. 1_I4B, "val(3:3:2) has one entry")
ans = Get(val, 3_I4B, 4_I4B, 2_I4B)
CALL OK(SIZE(ans) .EQ. 1_I4B, "val(3:4:2) has one entry")
ans = Get(val, 5_I4B, 2_I4B, -2_I4B)
CALL OK(SIZE(ans) .EQ. 2_I4B, "val(5:2:-2) has two entries")

END PROGRAM main
