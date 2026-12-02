!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Clearenv

PROGRAM main
USE SystemEnvironment_Method, ONLY: System_Clearenv
USE SystemEnvironment_Method, ONLY: System_Getenv
USE SystemEnvironment_Method, ONLY: System_Putenv
USE SystemEnvironment_Method, ONLY: System_Readenv
USE SystemInterface, ONLY: System_Initenv
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(:), ALLOCATABLE :: string
INTEGER :: ierr

CALL System_Putenv("EASIFEM_CLEARENV=one")

! Test 1: deletes all variables
CALL System_Clearenv(ierr)
CALL OK(ierr .EQ. 0, "System_Clearenv: ierr is zero")
CALL OK(System_Getenv("EASIFEM_CLEARENV", "gone") .EQ. "gone", &
        "System_Clearenv: variable is deleted")
CALL System_Initenv()
string = System_Readenv()
CALL OK(string .EQ. "", "System_Clearenv: environment is empty")

! Test 2: an empty environment can be cleared
CALL System_Clearenv()
CALL OK(.TRUE., "System_Clearenv: empty environment")

! Test 3: variables can be set again
CALL System_Putenv("EASIFEM_CLEARENV=two")
CALL OK(System_Getenv("EASIFEM_CLEARENV") .EQ. "two", &
        "System_Clearenv: set again")
END PROGRAM main
