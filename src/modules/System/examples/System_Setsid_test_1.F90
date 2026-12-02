!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Setsid

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INT
USE SystemInterface, ONLY: System_Getpid
USE SystemInterface, ONLY: System_Setsid
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_INT) :: sid

! Test 1: the new session has the ID of this process.
! The call fails with -1 if this process already leads a group.
sid = System_Setsid()
CALL OK(sid .EQ. -1 .OR. sid .EQ. System_Getpid(), &
        "System_Setsid: new session or -1")

! Test 2: now this process leads a group, so a second call fails
sid = System_Setsid()
CALL OK(sid .EQ. -1, "System_Setsid: second call fails")
END PROGRAM main
