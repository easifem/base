!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Get with a real dataType for a vector of RealVector_

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE RealVector_Method, ONLY: Get
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj(2)
REAL(DFP), ALLOCATABLE :: ans(:)
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

obj(1) = [1.5_DFP, 2.5_DFP, 3.5_DFP]
obj(2) = [4.5_DFP, 5.5_DFP]

! Test 1: all entries, obj(1) first then obj(2)
ans = Get(obj=obj, dataType=1.0_DFP)
CALL OK(SIZE(ans) .EQ. 5, "Get: vector of obj, size")
CALL OK(ALL(ABS(ans - [1.5_DFP, 2.5_DFP, 3.5_DFP, 4.5_DFP, &
                       5.5_DFP]) .LT. tol), &
        "Get: vector of obj, all entries")

! Test 2: entries nodenum of each obj(i)
ans = Get(obj=obj, nodenum=[2, 1], dataType=1.0_DFP)
CALL OK(ALL(ABS(ans - [2.5_DFP, 1.5_DFP, 5.5_DFP, 4.5_DFP]) &
            .LT. tol), "Get: vector of obj, nodenum")

! Test 3: entries istart:iend:stride of each obj(i)
ans = Get(obj=obj, istart=2, iend=1, stride=-1, dataType=1.0_DFP)
CALL OK(ALL(ABS(ans - [2.5_DFP, 1.5_DFP, 5.5_DFP, 4.5_DFP]) &
            .LT. tol), "Get: vector of obj, istart:iend:stride")

END PROGRAM main
