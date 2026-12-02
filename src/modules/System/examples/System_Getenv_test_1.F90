!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Getenv

PROGRAM main
USE SystemEnvironment_Method, ONLY: System_Getenv
USE SystemEnvironment_Method, ONLY: System_Putenv
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(:), ALLOCATABLE :: val

CALL System_Putenv("EASIFEM_GETENV=one")
CALL System_Putenv("EASIFEM_GETENV_EMPTY=")

! Test 1: the result has the length of the value
val = System_Getenv("EASIFEM_GETENV")
CALL OK(val .EQ. "one" .AND. LEN(val) .EQ. 3, "System_Getenv: value")

! Test 2: the default is not used for a variable with a value
val = System_Getenv("EASIFEM_GETENV", "other")
CALL OK(val .EQ. "one", "System_Getenv: default is not used")

! Test 3: the result is empty if the variable does not exist
val = System_Getenv("EASIFEM_GETENV_NO_SUCH")
CALL OK(LEN(val) .EQ. 0, "System_Getenv: no such variable")

! Test 4: the default is used if the variable does not exist
val = System_Getenv("EASIFEM_GETENV_NO_SUCH", "other")
CALL OK(val .EQ. "other", "System_Getenv: default")

! Test 5: the default is used if the variable is empty
val = System_Getenv("EASIFEM_GETENV_EMPTY", "other")
CALL OK(val .EQ. "other", "System_Getenv: default of an empty variable")

! Test 6: an empty name
val = System_Getenv("", "other")
CALL OK(val .EQ. "other", "System_Getenv: empty name")
END PROGRAM main
