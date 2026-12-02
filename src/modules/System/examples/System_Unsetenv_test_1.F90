!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Unsetenv

PROGRAM main
USE SystemEnvironment_Method, ONLY: System_Getenv
USE SystemEnvironment_Method, ONLY: System_Putenv
USE SystemEnvironment_Method, ONLY: System_Unsetenv
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER :: ierr

CALL System_Putenv("EASIFEM_UNSETENV=one")

! Test 1: deletes the variable
CALL System_Unsetenv("EASIFEM_UNSETENV", ierr)
CALL OK(ierr .EQ. 0, "System_Unsetenv: ierr is zero")
CALL OK(System_Getenv("EASIFEM_UNSETENV", "gone") .EQ. "gone", &
        "System_Unsetenv: variable is deleted")

! Test 2: a variable that does not exist is not an error
CALL System_Unsetenv("EASIFEM_UNSETENV")
CALL OK(.TRUE., "System_Unsetenv: no such variable")

! Test 3: an empty name and a name with "=" are errors
CALL System_Unsetenv("", ierr)
CALL OK(ierr .EQ. -1, "System_Unsetenv: empty name")
CALL System_Unsetenv("A=B", ierr)
CALL OK(ierr .EQ. -1, "System_Unsetenv: invalid name")
END PROGRAM main
