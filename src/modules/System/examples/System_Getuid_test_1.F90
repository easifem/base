!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Getuid

PROGRAM main
USE SystemInterface, ONLY: System_Geteuid
USE SystemInterface, ONLY: System_Getuid
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the real user is the effective user of a normal program
CALL OK(System_Getuid() .EQ. System_Geteuid(), &
        "System_Getuid: same as the effective user")

! Test 2: the result does not change
CALL OK(System_Getuid() .EQ. System_Getuid(), "System_Getuid: same result")
END PROGRAM main
