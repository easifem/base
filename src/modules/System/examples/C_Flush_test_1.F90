!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Flush

PROGRAM main
USE SystemInterface, ONLY: C_Flush
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: flushing the C streams returns, also when called twice
CALL C_Flush()
CALL C_Flush()
CALL OK(.TRUE., "C_Flush: returns")
END PROGRAM main
