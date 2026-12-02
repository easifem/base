!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Putenv

PROGRAM main
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemEnvironment_Method, ONLY: System_Getenv
USE SystemInterface, ONLY: C_Putenv
USE Test_Method, ONLY: OK
IMPLICIT NONE

! the string becomes part of the environment, so it must be saved
CHARACTER(kind=C_CHAR, len=32), SAVE, TARGET :: str1, str2
INTEGER(C_INT) :: ierr

! Test 1: sets a new variable
str1 = "EASIFEM_C_PUTENV=one"//C_NULL_CHAR
ierr = C_Putenv(str1)
CALL OK(ierr .EQ. 0, "C_Putenv: returns zero")
CALL OK(System_Getenv("EASIFEM_C_PUTENV") .EQ. "one", &
        "C_Putenv: new variable")

! Test 2: changes the variable
str2 = "EASIFEM_C_PUTENV=two"//C_NULL_CHAR
ierr = C_Putenv(str2)
CALL OK(System_Getenv("EASIFEM_C_PUTENV") .EQ. "two", &
        "C_Putenv: changed variable")
END PROGRAM main
