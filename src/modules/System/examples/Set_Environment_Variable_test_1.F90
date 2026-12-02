!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Set_Environment_Variable

PROGRAM main
USE SystemEnvironment_Method, ONLY: Set_Environment_Variable
USE SystemEnvironment_Method, ONLY: System_Getenv
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER :: ierr

! Test 1: sets a new variable
CALL Set_Environment_Variable("EASIFEM_SETENV", "one", ierr)
CALL OK(ierr .EQ. 0, "Set_Environment_Variable: STATUS is zero")
CALL OK(System_Getenv("EASIFEM_SETENV") .EQ. "one", &
        "Set_Environment_Variable: new variable")

! Test 2: changes the variable
CALL Set_Environment_Variable("EASIFEM_SETENV", "two")
CALL OK(System_Getenv("EASIFEM_SETENV") .EQ. "two", &
        "Set_Environment_Variable: changed variable")

! Test 3: a name with "=" is an error
CALL Set_Environment_Variable("A=B", "two", ierr)
CALL OK(ierr .NE. 0, "Set_Environment_Variable: invalid name")
END PROGRAM main
