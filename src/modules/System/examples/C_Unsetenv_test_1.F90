!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Unsetenv

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemEnvironment_Method, ONLY: System_Getenv
USE SystemEnvironment_Method, ONLY: System_Putenv
USE SystemInterface, ONLY: C_Unsetenv
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_INT) :: ierr

CALL System_Putenv("EASIFEM_C_UNSETENV=one")

! Test 1: deletes the variable
ierr = C_Unsetenv("EASIFEM_C_UNSETENV"//C_NULL_CHAR)
CALL OK(ierr .EQ. 0, "C_Unsetenv: returns zero")
CALL OK(System_Getenv("EASIFEM_C_UNSETENV", "gone") .EQ. "gone", &
        "C_Unsetenv: variable is deleted")

! Test 2: a variable that does not exist is not an error
ierr = C_Unsetenv("EASIFEM_C_UNSETENV"//C_NULL_CHAR)
CALL OK(ierr .EQ. 0, "C_Unsetenv: no such variable")

! Test 3: a name with "=" is an error
ierr = C_Unsetenv("A=B"//C_NULL_CHAR)
CALL OK(ierr .EQ. -1, "C_Unsetenv: invalid name")
END PROGRAM main
