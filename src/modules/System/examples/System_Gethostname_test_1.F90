!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Gethostname

PROGRAM main
USE SystemProcess_Method, ONLY: System_Gethostname
USE SystemProcess_Method, ONLY: System_Uname
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(:), ALLOCATABLE :: hostName
CHARACTER(256) :: nodeName
INTEGER :: ierr

! Test 1: the host name is not empty
CALL System_Gethostname(hostName, ierr)
CALL OK(ierr .EQ. 0, "System_Gethostname: ierr is zero")
CALL OK(LEN(hostName) .GT. 0, "System_Gethostname: not empty")

! Test 2: same name as System_Uname
CALL System_Uname("n", nodeName)
CALL OK(hostName .EQ. nodeName, "System_Gethostname: same as System_Uname")
END PROGRAM main
