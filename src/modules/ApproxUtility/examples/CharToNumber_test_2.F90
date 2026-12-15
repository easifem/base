!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing CharToNumber with stat, which reports wrong input

PROGRAM main
USE ApproxUtility, ONLY: CharToNumber
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: REAL32
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: valid integers
BLOCK
  INTEGER(I4B) :: aint, stat
  CALL CharToNumber(aint, "12", stat)
  CALL OK(stat .EQ. 0 .AND. aint .EQ. 12, "integer")
  CALL CharToNumber(aint, "  -42  ", stat)
  CALL OK(stat .EQ. 0 .AND. aint .EQ. -42, "integer with blanks around")
  CALL CharToNumber(aint, "+007", stat)
  CALL OK(stat .EQ. 0 .AND. aint .EQ. 7, "integer with plus and zeros")
END BLOCK

! Test 2: strings that are not an integer
BLOCK
  INTEGER(I4B) :: aint(8), stat(8)
  aint = 5
  CALL CharToNumber(aint, ["   ", "abc", "1 2", "1,2", "1.5", "-  ", &
                           "--1", "1-2"], stat)
  CALL OK(ALL(stat .NE. 0), "wrong integers: stat is nonzero")
  CALL OK(ALL(aint .EQ. 0), "wrong integers: the number is 0")
  CALL CharToNumber(aint(1), "", stat(1))
  CALL OK(stat(1) .NE. 0, "zero-length string for an integer")
END BLOCK

! Test 3: range of the integers
BLOCK
  INTEGER(INT8) :: i8
  INTEGER(INT16) :: i16
  INTEGER(INT32) :: i32
  INTEGER(INT64) :: i64
  INTEGER(I4B) :: stat

  CALL CharToNumber(i8, "127", stat)
  CALL OK(stat .EQ. 0 .AND. i8 .EQ. HUGE(i8), "INT8: largest")
  CALL CharToNumber(i8, "-128", stat)
  CALL OK(stat .EQ. 0 .AND. INT(i8) .EQ. -128, "INT8: smallest")
  CALL CharToNumber(i8, "300", stat)
  CALL OK(stat .NE. 0, "INT8: out of range")
  CALL CharToNumber(i8, "-129", stat)
  CALL OK(stat .NE. 0, "INT8: out of range, negative")

  CALL CharToNumber(i16, "32767", stat)
  CALL OK(stat .EQ. 0 .AND. i16 .EQ. HUGE(i16), "INT16: largest")
  CALL CharToNumber(i16, "32768", stat)
  CALL OK(stat .NE. 0, "INT16: out of range")

  CALL CharToNumber(i32, "2147483647", stat)
  CALL OK(stat .EQ. 0 .AND. i32 .EQ. HUGE(i32), "INT32: largest")
  CALL CharToNumber(i32, "2147483648", stat)
  CALL OK(stat .NE. 0, "INT32: out of range")

  CALL CharToNumber(i64, "9223372036854775807", stat)
  CALL OK(stat .EQ. 0 .AND. i64 .EQ. HUGE(i64), "INT64: largest")
  CALL CharToNumber(i64, "-9223372036854775808", stat)
  CALL OK(stat .EQ. 0 .AND. i64 + HUGE(i64) .EQ. -1_INT64, &
          "INT64: smallest")
  CALL CharToNumber(i64, "9223372036854775808", stat)
  CALL OK(stat .NE. 0, "INT64: out of range")
  CALL CharToNumber(i64, "-9223372036854775809", stat)
  CALL OK(stat .NE. 0, "INT64: out of range, negative")
END BLOCK

! Test 4: valid reals
BLOCK
  REAL(DFP) :: areal
  INTEGER(I4B) :: stat
  CALL CharToNumber(areal, " 12.25 ", stat)
  CALL OK(stat .EQ. 0, "real: stat")
  CALL OK(ABS(areal - 12.25_DFP) .LT. tol, "real")
  CALL CharToNumber(areal, "-2.5E+02", stat)
  CALL OK(stat .EQ. 0, "real with exponent: stat")
  CALL OK(ABS(areal + 250.0_DFP) .LT. tol, "real with exponent")
  CALL CharToNumber(areal, "5", stat)
  CALL OK(stat .EQ. 0, "real without decimal point: stat")
  CALL OK(ABS(areal - 5.0_DFP) .LT. tol, "real without decimal point")
END BLOCK

! Test 5: strings that are not a real
BLOCK
  REAL(DFP) :: areal(5)
  REAL(REAL32) :: small
  INTEGER(I4B) :: stat(5)
  areal = 5.0_DFP
  CALL CharToNumber(areal, ["      ", "abc   ", "1. 2  ", "1.5,2 ", &
                            "1E+999"], stat)
  CALL OK(ALL(stat .NE. 0), "wrong reals: stat is nonzero")
  CALL OK(ALL(ABS(areal) .LT. tol), "wrong reals: the number is 0")
  CALL CharToNumber(areal(1), "", stat(1))
  CALL OK(stat(1) .NE. 0, "zero-length string for a real")
  CALL CharToNumber(small, "1.0E+100", stat(1))
  CALL OK(stat(1) .NE. 0, "REAL32: out of range")
END BLOCK

! Test 6: a string longer than 9999 characters, also without stat
BLOCK
  CHARACTER(12000) :: long
  INTEGER(I4B) :: aint, stat
  REAL(DFP) :: areal
  long = "42"
  CALL CharToNumber(aint, long, stat)
  CALL OK(stat .EQ. 0, "long string: stat")
  CALL OK(aint .EQ. 42, "long string")
  CALL CharToNumber(aint, long)
  CALL OK(aint .EQ. 42, "long string without stat, integer")
  CALL CharToNumber(areal, long)
  CALL OK(ABS(areal - 42.0_DFP) .LT. tol, &
          "long string without stat, real")
END BLOCK

END PROGRAM main
