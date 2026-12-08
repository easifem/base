!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Get with a real dataType for one RealVector_

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE RealVector_Method, ONLY: Get
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj, empty
REAL(DFP), ALLOCATABLE :: ans(:)
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

obj = [1.0_DFP, 2.5_DFP, 3.0_DFP, 4.5_DFP, 5.0_DFP]

! Test 1: all entries
ans = Get(obj=obj, dataType=1.0_DFP)
CALL OK(SIZE(ans) .EQ. 5, "Get: all entries, size")
CALL OK(ALL(ABS(ans - obj%val) .LT. tol), "Get: all entries, values")

! Test 2: unallocated obj gives an empty result
ans = Get(obj=empty, dataType=1.0_DFP)
CALL OK(SIZE(ans) .EQ. 0, "Get: empty obj")

! Test 3: selected entries
ans = Get(obj=obj, nodenum=[4, 2], dataType=1.0_DFP)
CALL OK(ALL(ABS(ans - [4.5_DFP, 2.5_DFP]) .LT. tol), "Get: nodenum")

! Test 4: entries istart:iend:stride
ans = Get(obj=obj, istart=2, iend=5, stride=2, dataType=1.0_DFP)
CALL OK(ALL(ABS(ans - [2.5_DFP, 4.5_DFP]) .LT. tol), &
        "Get: istart:iend:stride")

! Test 5: one entry
BLOCK
  REAL(DFP) :: aval
  aval = Get(obj=obj, nodenum=4, dataType=1.0_DFP)
  CALL OK(ABS(aval - 4.5_DFP) .LT. tol, "Get: one entry")
END BLOCK

END PROGRAM main
