!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Getgid

PROGRAM main
USE SystemInterface, ONLY: System_Getegid
USE SystemInterface, ONLY: System_Getgid
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the real group is the effective group of a normal program
CALL OK(System_Getgid() .EQ. System_Getegid(), &
        "System_Getgid: same as the effective group")

! Test 2: the group ID is not negative
CALL OK(System_Getgid() .GE. 0, "System_Getgid: not negative")
END PROGRAM main
