!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Issock

PROGRAM main
USE SystemEnquiry_Method, ONLY: System_Issock
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a directory is not a socket
CALL OK(.NOT. System_Issock("/tmp"), "System_Issock: directory")

! Test 2: a file that does not exist
CALL OK(.NOT. System_Issock("/easifem_no_such_file"), &
        "System_Issock: does not exist")
END PROGRAM main
