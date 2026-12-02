!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Getsid

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INT
USE SystemInterface, ONLY: System_Getpid
USE SystemInterface, ONLY: System_Getsid
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_INT) :: pid, sid

! Test 1: zero means the calling process
pid = 0
sid = System_Getsid(pid)
CALL OK(sid .GE. 0, "System_Getsid: calling process")

! Test 2: the same session for the process ID of this process
pid = System_Getpid()
CALL OK(sid .EQ. System_Getsid(pid), "System_Getsid: own process ID")
END PROGRAM main
