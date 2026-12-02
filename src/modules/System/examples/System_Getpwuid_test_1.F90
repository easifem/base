!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Getpwuid

PROGRAM main
USE GlobalData, ONLY: INT64
USE SystemProcess_Method, ONLY: System_Getpwuid
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(:), ALLOCATABLE :: uname

! Test 1: user 0 is root
uname = System_Getpwuid(0)
CALL OK(uname .EQ. "root", "System_Getpwuid: name of user 0")

! Test 2: the user ID can have any integer kind
uname = System_Getpwuid(0_INT64)
CALL OK(uname .EQ. "root", "System_Getpwuid: INT64")

! Test 3: the name is blank if the user does not exist
uname = System_Getpwuid(1999999999)
CALL OK(uname .EQ. "", "System_Getpwuid: no such user")
END PROGRAM main
