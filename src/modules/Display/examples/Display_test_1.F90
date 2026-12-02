!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Display writes strings and a logical scalar

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u, n
CHARACTER(120) :: lines(10)

! Test 1: a message
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(msg="hello world", unitNo=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 1, "string: one line")
CALL OK(lines(1) .EQ. "hello world", "string: text")

! Test 2: a message and a value
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(val="beam", msg="name=", unitNo=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 1, "string value: one line")
CALL OK(lines(1) .EQ. "name=beam", "string value: msg then val")

! Test 3: advance=.FALSE. keeps the next item on the same line
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(msg="first", unitNo=u, advance=.FALSE.)
CALL Display(msg="second", unitNo=u, advance=.TRUE.)
CALL Display(msg="third", unitNo=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 2, "string, advance: two lines")
CALL OK(lines(1) .EQ. "first,  second", "string, advance: first line")
CALL OK(lines(2) .EQ. "third", "string, advance: second line")

! Test 4: a logical scalar
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(val=.TRUE., msg="flag:", unitNo=u)
CALL Display(val=.FALSE., msg="flag:", unitNo=u)
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 2, "logical: two lines")
CALL OK(lines(1) .EQ. "flag: TRUE", "logical: TRUE")
CALL OK(lines(2) .EQ. "flag: FALSE", "logical: FALSE")

! Test 5: a logical scalar with advance="NO"
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL Display(val=.TRUE., msg="a:", unitNo=u, advance="NO")
CALL Display(val=.FALSE., msg="b:", unitNo=u, advance="YES")
CALL ReadLines(u, lines, n)
CALL OK(n .EQ. 1, "logical, advance: one line")
CALL OK(lines(1) .EQ. "a: TRUE,  b: FALSE", "logical, advance: text")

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
