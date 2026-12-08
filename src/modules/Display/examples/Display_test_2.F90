!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Display writes real, integer and complex scalars

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, n
CHARACTER(120) :: lines(10)

! Test 1: real scalar, six significant digits
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(val=1.5_DFP, msg="x=", unitNo=u)
CALL Display(val=-2.25_DFP, msg="x=", unitNo=u)
CALL Display(val=0.0_DFP, msg="x=", unitNo=u)
CALL Display(val=1234567.0_DFP, msg="x=", unitNo=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 4, "real: four lines")
CALL OK(lines(1) .EQ. "x=1.50000", "real: positive")
CALL OK(lines(2) .EQ. "x=-2.25000", "real: negative")
CALL OK(lines(3) .EQ. "x=0.00000", "real: zero")
CALL OK(lines(4) .EQ. "x=1.23457E+6", "real: large, exponent form")

! Test 2: integer scalar
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(val=42_I4B, msg="n=", unitNo=u)
CALL Display(val=-7_I4B, msg="n=", unitNo=u)
CALL Display(val=0_I4B, msg="n=", unitNo=u)
CALL Display(val=2147483647_I4B, msg="n=", unitNo=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 4, "integer: four lines")
CALL OK(lines(1) .EQ. "n=42", "integer: positive")
CALL OK(lines(2) .EQ. "n=-7", "integer: negative")
CALL OK(lines(3) .EQ. "n=0", "integer: zero")
CALL OK(lines(4) .EQ. "n=2147483647", "integer: large")

! Test 3: complex scalar
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(val=CMPLX(1.5, -2.25, KIND=DFPC), msg="z=", unitNo=u)
CALL Display(val=CMPLX(1.5, 2.25, KIND=DFPC), msg="z=", unitNo=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 2, "complex: two lines")
CALL OK(lines(1) .EQ. "z=1.50000 - 2.25000i", "complex: negative imag")
CALL OK(lines(2) .EQ. "z=1.50000 + 2.25000i", "complex: positive imag")

! Test 4: blanks at the end of msg are kept
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(val=42_I4B, msg="n = ", unitNo=u)
CALL ReadLines(u, lines, n)
CALL OK(lines(1) .EQ. "n = 42", "trailing blank of msg is kept")

! Test 5: advance="NO" keeps the next item on the same line
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(val=1_I4B, msg="a=", unitNo=u, advance="NO")
CALL Display(val=1.5_DFP, msg="b=", unitNo=u, advance="no")
CALL Display(val=2_I4B, msg="c=", unitNo=u, advance="YES")
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 1, "advance: one line")
CALL OK(lines(1) .EQ. "a=1,  b=1.50000,  c=2", "advance: text")

! Test 6: advance="DOUBLE" adds an empty line
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(val=1_I4B, msg="a=", unitNo=u, advance="DOUBLE")
CALL Display(val=2_I4B, msg="b=", unitNo=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 3, "double: three lines")
CALL OK(lines(2) .EQ. "", "double: empty line")
CALL OK(lines(3) .EQ. "b=2", "double: next item")

CONTAINS

! Reads all lines of u and closes it
SUBROUTINE ReadLines(u, lines, n)
  INTEGER(I4B), INTENT(IN) :: u
  CHARACTER(*), INTENT(OUT) :: lines(:)
  INTEGER(I4B), INTENT(OUT) :: n
  CHARACTER(LEN(lines)) :: buffer
  INTEGER :: ios

  REWIND (u)
  lines = ""
  n = 0
  DO
    READ (u, "(A)", IOSTAT=ios) buffer
    IF (ios .NE. 0) EXIT
    n = n + 1
    IF (n .LE. SIZE(lines)) lines(n) = buffer
  END DO
  CLOSE (u)
END SUBROUTINE ReadLines

END PROGRAM main
