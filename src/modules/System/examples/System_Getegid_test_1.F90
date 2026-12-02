!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Getegid

PROGRAM main
USE SystemInterface, ONLY: System_Getegid
USE SystemInterface, ONLY: System_Getgid
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the effective group is the real group of a normal program
CALL OK(System_Getegid() .EQ. System_Getgid(), &
        "System_Getegid: same as the real group")

! Test 2: the group ID is not negative
CALL OK(System_Getegid() .GE. 0, "System_Getegid: not negative")
END PROGRAM main
