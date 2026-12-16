!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: ToString of integers with width 0 and a sign or leading zeros

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(INT32) :: x(2)

x = [5_INT32, 10_INT32]

! The plus sign needs one more character
CALL OK(ToString(x, "SP,I0") .EQ. "+5, +10", "SP,I0")
CALL OK(ToString(x(1), "SP,I0") .EQ. "+5", "scalar, SP,I0")
CALL OK(ToString(-x, "SP,I0") .EQ. "-5, -10", "negative, SP,I0")
CALL OK(ToString(x, "I0") .EQ. "5, 10", "I0")

! The format asks for leading zeros
CALL OK(ToString(x, "I0.3") .EQ. "005, 010", "I0.3")
CALL OK(ToString(x, "SP,I0.3") .EQ. "+005, +010", "SP,I0.3")
CALL OK(ToString(x(1), "I0.40") .EQ. REPEAT("0", 39)//"5", "I0.40")

! Binary digits need more characters than decimal digits
CALL OK(ToString(x, "B0") .EQ. "101, 1010", "B0")

! The other kinds
CALL OK(ToString([5_INT8, 127_INT8], "SP,I0") .EQ. "+5, +127", "INT8")
CALL OK(ToString([5_INT16, 10_INT16], "SP,I0") .EQ. "+5, +10", "INT16")
CALL OK(ToString([5_INT64, HUGE(1_INT64)], "SP,I0") .EQ. &
        "+5, +9223372036854775807", "INT64")

! An illegal format
CALL OK(ToString(x, "I") .EQ. "Illegal format", "illegal format")

END PROGRAM main
