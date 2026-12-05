!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing the overwrite argument of C_Setenv

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemEnvironment_Method, ONLY: System_Getenv
USE SystemInterface, ONLY: C_Setenv
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: vname = "EASIFEM_C_SETENV_2"//C_NULL_CHAR
INTEGER(C_INT) :: ierr

ierr = C_Setenv(vname, "one"//C_NULL_CHAR, 1_C_INT)

! Test 1: a non-zero overwrite replaces the value
ierr = C_Setenv(vname, "two"//C_NULL_CHAR, 1_C_INT)
CALL OK(ierr .EQ. 0 .AND. System_Getenv("EASIFEM_C_SETENV_2") .EQ. "two", &
        "C_Setenv: overwrite")

! Test 2: a zero overwrite keeps the old value
ierr = C_Setenv(vname, "three"//C_NULL_CHAR, 0_C_INT)
CALL OK(ierr .EQ. 0 .AND. System_Getenv("EASIFEM_C_SETENV_2") .EQ. "two", &
        "C_Setenv: keep")
END PROGRAM main
