!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: ArgSort with a name of fewer than four characters
!
! The short name is the start of a longer string. ArgSort must not read
! the rest of the string. Equal entries show which algorithm it uses,
! because heap sort changes their order.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SortUtility, ONLY: ArgSort
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(8) :: name
INTEGER(I4B) :: x(10)
REAL(DFP) :: y(10)

name = "HEAPSORT"
x = 1_I4B
y = 1.0_DFP

! Test 1: a short name selects the default algorithm
CALL OK(ALL(ArgSort(x, name(1:2)) .EQ. ArgSort(x)), "int, two characters")
CALL OK(ALL(ArgSort(y, name(1:3)) .EQ. ArgSort(y)), &
        "real, three characters")
CALL OK(ALL(ArgSort(x, name(1:0)) .EQ. ArgSort(x)), "int, empty name")

! Test 2: four characters are enough
CALL OK(ALL(ArgSort(x, name(1:4)) .EQ. ArgSort(x, name)), &
        "int, four characters")
END PROGRAM main
