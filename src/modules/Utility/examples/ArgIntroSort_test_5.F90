!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: ArgIntroSort does not need arg on entry
!
! Description:
!   Regression test for issue 830. ArgIntroSort used the values of arg
!   on entry, but ArgHeapSort sets arg itself. Here arg holds 1 on
!   entry, so the old code returned 1 in every entry.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SortUtility, ONLY: ArgHeapSort
USE SortUtility, ONLY: ArgIntroSort
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: x(3), arg(3), arg2(3), long(5), single(1)
INTEGER(I4B) :: y(40), argy(40), ii
REAL(DFP) :: r(3)

x = [3_I4B, 1_I4B, 2_I4B]
r = REAL(x, DFP)

! Test 1: same result as ArgHeapSort
arg = 1
CALL ArgIntroSort(x, arg)
CALL ArgHeapSort(x, arg2)
CALL OK(ALL(arg .EQ. [2, 3, 1]), "I4B: arg")
CALL OK(ALL(arg .EQ. arg2), "I4B: same as ArgHeapSort")

arg = 1
CALL ArgIntroSort(r, arg)
CALL OK(ALL(arg .EQ. [2, 3, 1]), "DFP: arg")

! Test 2: vector that is long enough for the quick sort step
y = [(41_I4B - ii, ii=1, 40)]
argy = 1
CALL ArgIntroSort(y, argy)
CALL OK(ALL(argy .EQ. y), "long vector")

! Test 3: vector of size 1
single = 7
CALL ArgIntroSort(x(1:1), single)
CALL OK(single(1) .EQ. 1, "size 1")

! Test 4: arg is longer or shorter than the vector
long = 1
CALL ArgIntroSort(x, long)
CALL OK(ALL(long .EQ. [2, 3, 1, 0, 0]), "longer arg")

arg = 1
CALL ArgIntroSort(x, arg(1:2))
CALL OK(ALL(arg .EQ. [2, 1, 1]), "shorter arg")

END PROGRAM main
