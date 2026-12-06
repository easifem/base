!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing Get with an empty istart:iend:stride range

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE RealVector_Method, ONLY: Get
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj, objs(2)
REAL(DFP), ALLOCATABLE :: ans(:)
REAL(REAL32), ALLOCATABLE :: ans32(:)
REAL(REAL64), ALLOCATABLE :: ans64(:)
INTEGER(I4B), ALLOCATABLE :: ians(:)

obj = [1.0_DFP, 2.0_DFP, 3.0_DFP]
objs(1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
objs(2) = [4.0_DFP, 5.0_DFP, 6.0_DFP]

! Test 1: real result, positive stride, istart > iend
ans = Get(obj=obj, istart=2, iend=1, stride=3, dataType=1.0_DFP)
CALL OK(SIZE(ans) .EQ. 0, "Get: empty range, stride 3")

! Test 2: real result, negative stride, istart < iend
ans = Get(obj=obj, istart=1, iend=2, stride=-5, dataType=1.0_DFP)
CALL OK(SIZE(ans) .EQ. 0, "Get: empty range, stride -5")

! Test 3: integer result
ians = Get(obj=obj, istart=2, iend=1, stride=3, dataType=1_I4B)
CALL OK(SIZE(ians) .EQ. 0, "Get: empty range, integer")

! Test 4: array of obj, integer result
ians = Get(obj=objs, istart=2, iend=1, stride=3, dataType=1_I4B)
CALL OK(SIZE(ians) .EQ. 0, "Get: empty range, objs integer")

! Test 5: array of obj, REAL32 result
ans32 = Get(obj=objs, istart=2, iend=1, stride=3, &
            dataType=1.0_REAL32)
CALL OK(SIZE(ans32) .EQ. 0, "Get: empty range, objs REAL32")

! Test 6: array of obj, REAL64 result
ans64 = Get(obj=objs, istart=1, iend=2, stride=-5, &
            dataType=1.0_REAL64)
CALL OK(SIZE(ans64) .EQ. 0, "Get: empty range, objs REAL64")

! Test 7: array of obj, DFP result without dataType
ans = Get(obj=objs, istart=2, iend=1, stride=3)
CALL OK(SIZE(ans) .EQ. 0, "Get: empty range, objs DFP")

! Test 8: a non-empty range still works
ans = Get(obj=obj, istart=3, iend=1, stride=-2, dataType=1.0_DFP)
CALL OK(SIZE(ans) .EQ. 2, "Get: non-empty range, size")
CALL OK(ALL(ans .EQ. [3.0_DFP, 1.0_DFP]), &
        "Get: non-empty range, values")

END PROGRAM main
