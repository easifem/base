!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Putenv

PROGRAM main
USE SystemEnvironment_Method, ONLY: System_Getenv
USE SystemEnvironment_Method, ONLY: System_Putenv
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER :: err

! Test 1: sets a new variable
CALL System_Putenv("EASIFEM_PUTENV=one", err)
CALL OK(err .EQ. 0, "System_Putenv: err is zero")
CALL OK(System_Getenv("EASIFEM_PUTENV") .EQ. "one", &
        "System_Putenv: new variable")

! Test 2: changes the variable
CALL System_Putenv("EASIFEM_PUTENV=two three")
CALL OK(System_Getenv("EASIFEM_PUTENV") .EQ. "two three", &
        "System_Putenv: changed variable")

! Test 3: several variables keep their values
CALL System_Putenv("EASIFEM_PUTENV_2=four")
CALL OK(System_Getenv("EASIFEM_PUTENV") .EQ. "two three" .AND. &
        System_Getenv("EASIFEM_PUTENV_2") .EQ. "four", &
        "System_Putenv: two variables")
END PROGRAM main
