!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: ToString of empty vectors

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(INT8) :: i8(0)
INTEGER(INT16) :: i16(0)
INTEGER(INT32) :: i32(0)
INTEGER(INT64) :: i64(0)
REAL(REAL32) :: r32(0)
REAL(REAL64) :: r64(0)
COMPLEX(REAL32) :: c32(0)
COMPLEX(REAL64) :: c64(0)
LOGICAL(LGT) :: l(0)
INTEGER(I4B) :: x(3), n

! The default format
CALL OK(LEN(ToString(i8)) .EQ. 0, "INT8")
CALL OK(LEN(ToString(i16)) .EQ. 0, "INT16")
CALL OK(LEN(ToString(i32)) .EQ. 0, "INT32")
CALL OK(LEN(ToString(i64)) .EQ. 0, "INT64")
CALL OK(LEN(ToString(r32)) .EQ. 0, "REAL32")
CALL OK(LEN(ToString(r64)) .EQ. 0, "REAL64")
CALL OK(LEN(ToString(c32)) .EQ. 0, "complex REAL32")
CALL OK(LEN(ToString(c64)) .EQ. 0, "complex REAL64")
CALL OK(LEN(ToString(l)) .EQ. 0, "logical")

! A given format
CALL OK(LEN(ToString(i8, "I5")) .EQ. 0, "INT8, I5")
CALL OK(LEN(ToString(i16, "I5")) .EQ. 0, "INT16, I5")
CALL OK(LEN(ToString(i32, "I5")) .EQ. 0, "INT32, I5")
CALL OK(LEN(ToString(i32, "SP,I0.3")) .EQ. 0, "INT32, SP,I0.3")
CALL OK(LEN(ToString(i64, "I0")) .EQ. 0, "INT64, I0")
CALL OK(LEN(ToString(r32, "F0.3")) .EQ. 0, "REAL32, F0.3")
CALL OK(LEN(ToString(r64, "F8.3")) .EQ. 0, "REAL64, F8.3")
CALL OK(LEN(ToString(r64, "1PF0.3")) .EQ. 0, "REAL64, 1PF0.3")
CALL OK(LEN(ToString(c32, "F8.3")) .EQ. 0, "complex REAL32, F8.3")
CALL OK(LEN(ToString(c64, "F0.3")) .EQ. 0, "complex REAL64, F0.3")
CALL OK(LEN(ToString(l, "L3")) .EQ. 0, "logical, L3")

! An empty section of a vector, inside a longer text
x = [1, 2, 3]
n = 0
CALL OK("x = "//ToString(x(1:n))//";" .EQ. "x = ;", "empty section")
CALL OK(ToString(x) .EQ. "1, 2, 3", "full vector")

! An illegal format
CALL OK(ToString(i32, "I") .EQ. "Illegal format", "illegal format")

END PROGRAM main
