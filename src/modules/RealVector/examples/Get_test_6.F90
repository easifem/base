!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Get without dataType, which returns REAL(DFP) values

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE RealVector_Method, ONLY: Get
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj, empty, objs(2)
REAL(DFP), ALLOCATABLE :: ans(:)
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

obj = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
objs(1) = [1.0_DFP, 2.0_DFP]
objs(2) = [3.0_DFP, 4.0_DFP]

! Test 1: all entries of one obj
ans = Get(obj)
CALL OK(ALL(ABS(ans - obj%val) .LT. tol), "Get: one obj, all entries")

! Test 2: entries nodenum of one obj
ans = Get(obj=obj, nodenum=[4, 2])
CALL OK(ALL(ABS(ans - [4.0_DFP, 2.0_DFP]) .LT. tol), &
        "Get: one obj, nodenum")

! Test 3: entries istart:iend:stride of one obj
ans = Get(obj=obj, istart=4, iend=1, stride=-2)
CALL OK(ALL(ABS(ans - [4.0_DFP, 2.0_DFP]) .LT. tol), &
        "Get: one obj, istart:iend:stride")

! Test 4: unallocated obj gives an empty result
ans = Get(empty)
CALL OK(SIZE(ans) .EQ. 0, "Get: empty obj, all entries")
ans = Get(obj=empty, nodenum=[1, 2])
CALL OK(SIZE(ans) .EQ. 0, "Get: empty obj, nodenum")
ans = Get(obj=empty, istart=1, iend=2, stride=1)
CALL OK(SIZE(ans) .EQ. 0, "Get: empty obj, istart:iend:stride")

! Test 5: all entries of a vector of obj
ans = Get(objs)
CALL OK(ALL(ABS(ans - [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]) .LT. tol), &
        "Get: vector of obj, all entries")

! Test 6: entries nodenum of each objs(i)
ans = Get(obj=objs, nodenum=[2])
CALL OK(ALL(ABS(ans - [2.0_DFP, 4.0_DFP]) .LT. tol), &
        "Get: vector of obj, nodenum")

! Test 7: entries istart:iend:stride of each objs(i)
ans = Get(obj=objs, istart=1, iend=2, stride=1)
CALL OK(ALL(ABS(ans - [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]) .LT. tol), &
        "Get: vector of obj, istart:iend:stride")

END PROGRAM main
