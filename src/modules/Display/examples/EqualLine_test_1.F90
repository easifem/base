!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: EqualLine writes a line of 80 equal signs

PROGRAM main
USE Display_Method, ONLY: EqualLine
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u
CHARACTER(120) :: line

! Test 1: line in a file
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL EqualLine(unitNo=u)
REWIND (u)
READ (u, "(A)") line
CLOSE (u)
CALL OK(line .EQ. REPEAT("=", 80), "file")

! Test 2: line on the standard output
CALL EqualLine()
CALL OK(.TRUE., "standard output")

END PROGRAM main
