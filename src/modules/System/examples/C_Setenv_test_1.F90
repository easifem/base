!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Setenv

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemEnvironment_Method, ONLY: System_Getenv
USE SystemInterface, ONLY: C_Setenv
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_INT) :: ierr

! Test 1: sets a new variable
ierr = C_Setenv("EASIFEM_C_SETENV"//C_NULL_CHAR, "one"//C_NULL_CHAR, &
                1_C_INT)
CALL OK(ierr .EQ. 0, "C_Setenv: returns zero")
CALL OK(System_Getenv("EASIFEM_C_SETENV") .EQ. "one", &
        "C_Setenv: new variable")

! Test 2: an empty name is an error
ierr = C_Setenv(C_NULL_CHAR, "one"//C_NULL_CHAR, 1_C_INT)
CALL OK(ierr .EQ. -1, "C_Setenv: empty name")
END PROGRAM main
