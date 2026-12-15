!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Sort with a name of fewer than four characters

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SortUtility, ONLY: Sort
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: x(3)
REAL(DFP) :: y(3)

x = [3_I4B, 1_I4B, 2_I4B]
y = [3.0_DFP, 1.0_DFP, 2.0_DFP]

! Test 1: integers
CALL OK(ALL(Sort(x, "HS") .EQ. [1, 2, 3]), "int, two characters")
CALL OK(ALL(Sort(x, "") .EQ. [1, 2, 3]), "int, empty name")

! Test 2: reals
CALL OK(ALL(Sort(y, "Q") .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP]), &
        "real, one character")
END PROGRAM main
