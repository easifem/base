!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Getpid

PROGRAM main
USE SystemInterface, ONLY: System_Getpid
USE SystemInterface, ONLY: System_Getppid
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the process ID is positive
CALL OK(System_Getpid() .GT. 0, "System_Getpid: positive")

! Test 2: the result does not change
CALL OK(System_Getpid() .EQ. System_Getpid(), "System_Getpid: same result")

! Test 3: the parent is another process
CALL OK(System_Getpid() .NE. System_Getppid(), "System_Getpid: not parent")
END PROGRAM main
