!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: ToString with width 0 and a scale factor, such as 1PF0.3

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(REAL64) :: x(2)
REAL(REAL32) :: y(2)
COMPLEX(REAL64) :: z(2)

x = [1.5_REAL64, 22.25_REAL64]
y = [1.5_REAL32, 22.25_REAL32]
z = [(1.5_REAL64, 2.5_REAL64), (3.0_REAL64, -4.0_REAL64)]

! The scale factor kP multiplies the value by 10**k
CALL OK(ToString(x(1), "1PF0.3") .EQ. "15.000", "scalar, 1PF0.3")
CALL OK(ToString(x, "1PF0.3") .EQ. "15.000, 222.500", "vector, 1PF0.3")
CALL OK(ToString(x, "1P,F0.3") .EQ. "15.000, 222.500", "vector, 1P,F0.3")
CALL OK(ToString(y, "1PF0.3") .EQ. "15.000, 222.500", "Real32, 1PF0.3")

! A large scale factor needs a wider field
CALL OK(ToString(-x, "3PF0.1") .EQ. "-1500.0, -22250.0", "vector, 3PF0.1")
CALL OK(ToString(-y, "3PF0.1") .EQ. "-1500.0, -22250.0", "Real32, 3PF0.1")
CALL OK(ToString(z, "4PF0.1") .EQ. "15000.0 + 25000.0i, 30000.0 - 40000.0i", &
        "complex vector, 4PF0.1")

END PROGRAM main
