!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Anyinteger_to_64bit

PROGRAM main
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE System_Utility, ONLY: Anyinteger_to_64bit
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: all integer kinds
CALL OK(Anyinteger_to_64bit(-12_INT8) .EQ. -12_INT64, &
        "Anyinteger_to_64bit: INT8")
CALL OK(Anyinteger_to_64bit(1234_INT16) .EQ. 1234_INT64, &
        "Anyinteger_to_64bit: INT16")
CALL OK(Anyinteger_to_64bit(HUGE(1_INT32)) .EQ. 2147483647_INT64, &
        "Anyinteger_to_64bit: INT32")
CALL OK(Anyinteger_to_64bit(HUGE(1_INT64)) .EQ. HUGE(1_INT64), &
        "Anyinteger_to_64bit: INT64")

! Test 2: the function is elemental
CALL OK(ALL(Anyinteger_to_64bit([1, -2, 3]) .EQ. [1, -2, 3]), &
        "Anyinteger_to_64bit: elemental")
END PROGRAM main
