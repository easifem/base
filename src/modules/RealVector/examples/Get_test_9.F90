!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing Get for a vector of RealVector_ with an unallocated val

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

TYPE(RealVector_) :: objs(3)
REAL(DFP), ALLOCATABLE :: ans(:)
REAL(REAL32), ALLOCATABLE :: ans32(:)
REAL(REAL64), ALLOCATABLE :: ans64(:)
INTEGER(I4B), ALLOCATABLE :: ians(:)

! objs(2)%val is not allocated
objs(1) = [1.0_DFP, 2.0_DFP]
objs(3) = [3.0_DFP]

! Test 1: DFP result
ans = Get(objs)
CALL OK(SIZE(ans) .EQ. 3, "Get: unallocated entry, DFP size")
CALL OK(ALL(ans .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP]), &
        "Get: unallocated entry, DFP values")

! Test 2: integer result
ians = Get(obj=objs, dataType=1_I4B)
CALL OK(ALL(ians .EQ. [1, 2, 3]) .AND. SIZE(ians) .EQ. 3, &
        "Get: unallocated entry, integer")

! Test 3: REAL32 result
ans32 = Get(obj=objs, dataType=1.0_REAL32)
CALL OK(ALL(ans32 .EQ. [1.0_REAL32, 2.0_REAL32, 3.0_REAL32]) &
        .AND. SIZE(ans32) .EQ. 3, "Get: unallocated entry, REAL32")

! Test 4: REAL64 result
ans64 = Get(obj=objs, dataType=1.0_REAL64)
CALL OK(ALL(ans64 .EQ. [1.0_REAL64, 2.0_REAL64, 3.0_REAL64]) &
        .AND. SIZE(ans64) .EQ. 3, "Get: unallocated entry, REAL64")

END PROGRAM main
