!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: ArgHeapSort when arg and array have different sizes
!
! The array is the start of a longer vector. ArgHeapSort must not read
! the rest of that vector, which holds smaller values.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SortUtility, ONLY: ArgHeapSort
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: x(10), arg(10)
REAL(DFP) :: y(10)

x = -1_I4B
x(1:3) = [3_I4B, 1_I4B, 2_I4B]
y = REAL(x, kind=DFP)

! Test 1: arg is longer than array
CALL ArgHeapSort(x(1:3), arg)
CALL OK(ALL(arg(1:3) .EQ. [2, 3, 1]), "int, long arg")
CALL OK(ALL(arg(4:) .EQ. 0), "int, other entries are 0")

CALL ArgHeapSort(y(1:3), arg)
CALL OK(ALL(arg(1:3) .EQ. [2, 3, 1]), "real, long arg")
CALL OK(ALL(arg(4:) .EQ. 0), "real, other entries are 0")

! Test 2: arg is shorter than array
CALL ArgHeapSort(x, arg(1:3))
CALL OK(ALL(arg(1:3) .EQ. [2, 3, 1]), "int, short arg")

! Test 3: empty array
CALL ArgHeapSort(x(1:0), arg)
CALL OK(ALL(arg .EQ. 0), "int, empty array")
END PROGRAM main
