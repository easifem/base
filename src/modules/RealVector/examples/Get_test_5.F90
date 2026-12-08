!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Get that returns a RealVector_

PROGRAM main
USE BaseType, ONLY: RealVector_
USE BaseType, ONLY: TypeRealVector
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE RealVector_Method, ONLY: Get
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj(2), obj1, ans
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

obj(1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
obj(2) = [4.0_DFP, 5.0_DFP, 6.0_DFP]
obj1 = [10.0_DFP, 20.0_DFP, 30.0_DFP, 40.0_DFP]

! Test 1: join all entries of a vector of obj
ans = Get(obj=obj, dataType=TypeRealVector)
CALL OK(ALL(ABS(ans%val - [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, &
                           5.0_DFP, 6.0_DFP]) .LT. tol), &
        "Get: vector of obj, all entries as RealVector_")

! Test 2: join entries nodenum of each obj(i)
ans = Get(obj=obj, nodenum=[3, 2], dataType=TypeRealVector)
CALL OK(ALL(ABS(ans%val - [3.0_DFP, 2.0_DFP, 6.0_DFP, 5.0_DFP]) &
            .LT. tol), "Get: vector of obj, nodenum as RealVector_")

! Test 3: join entries istart:iend:stride of each obj(i)
ans = Get(obj=obj, istart=1, iend=3, stride=2, &
          dataType=TypeRealVector)
CALL OK(ALL(ABS(ans%val - [1.0_DFP, 3.0_DFP, 4.0_DFP, 6.0_DFP]) &
            .LT. tol), &
        "Get: vector of obj, istart:iend:stride as RealVector_")

! Test 4: entries nodenum of one obj
ans = Get(obj=obj1, nodenum=[4, 1], dataType=TypeRealVector)
CALL OK(ALL(ABS(ans%val - [40.0_DFP, 10.0_DFP]) .LT. tol), &
        "Get: one obj, nodenum as RealVector_")

! Test 5: entries istart:iend:stride of one obj
ans = Get(obj=obj1, istart=2, iend=4, stride=1, &
          dataType=TypeRealVector)
CALL OK(ALL(ABS(ans%val - [20.0_DFP, 30.0_DFP, 40.0_DFP]) .LT. tol), &
        "Get: one obj, istart:iend:stride as RealVector_")

END PROGRAM main
