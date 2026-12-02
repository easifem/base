!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Getlogin

PROGRAM main
USE SystemInterface, ONLY: System_Geteuid
USE SystemProcess_Method, ONLY: System_Getlogin
USE SystemProcess_Method, ONLY: System_Getpwuid
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(:), ALLOCATABLE :: login

! Test 1: the name is not empty.
! Without a login name, it is the name of the effective user.
login = System_Getlogin()
CALL OK(LEN(login) .GT. 0 .OR. &
        LEN(System_Getpwuid(System_Geteuid())) .EQ. 0, &
        "System_Getlogin: login name")

! Test 2: the result does not change
CALL OK(login .EQ. System_Getlogin(), "System_Getlogin: same result")
END PROGRAM main
