!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Getppid

PROGRAM main
USE SystemInterface, ONLY: System_Getpid
USE SystemInterface, ONLY: System_Getppid
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the parent process ID is not negative
CALL OK(System_Getppid() .GE. 0, "System_Getppid: not negative")

! Test 2: the parent is another process
CALL OK(System_Getppid() .NE. System_Getpid(), &
        "System_Getppid: not this process")
END PROGRAM main
