!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Getgrgid

PROGRAM main
USE GlobalData, ONLY: INT64
USE SystemProcess_Method, ONLY: System_Getgrgid
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(:), ALLOCATABLE :: gname

! Test 1: group 0 has a name (root or wheel)
gname = System_Getgrgid(0)
CALL OK(LEN(gname) .GT. 0, "System_Getgrgid: name of group 0")

! Test 2: the group ID can have any integer kind
CALL OK(gname .EQ. System_Getgrgid(0_INT64), "System_Getgrgid: INT64")

! Test 3: the name is blank if the group does not exist
gname = System_Getgrgid(1999999999)
CALL OK(gname .EQ. "", "System_Getgrgid: no such group")
END PROGRAM main
