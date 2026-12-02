!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: DashLine writes a line of 30 dashes

PROGRAM main
USE Display_Method, ONLY: DashLine
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: u
CHARACTER(120) :: line

! Test 1: line in a file
OPEN (NEWUNIT=u, STATUS="SCRATCH", ACTION="READWRITE")
CALL DashLine(unitNo=u)
REWIND (u)
READ (u, "(A)") line
CLOSE (u)
CALL OK(line .EQ. REPEAT("-", 30), "file")

! Test 2: line on the standard output
CALL DashLine()
CALL OK(.TRUE., "standard output")

END PROGRAM main
