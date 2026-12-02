!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Readenv

PROGRAM main
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemEnvironment_Method, ONLY: System_Putenv
USE SystemInterface, ONLY: C_Readenv
USE SystemInterface, ONLY: System_Initenv
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER, PARAMETER :: n = 4096
CHARACTER(kind=C_CHAR) :: buf(n + 1)

! the environment table has at least one entry
CALL System_Putenv("EASIFEM_C_READENV=1")

! Test 1: reads the first entry, which has the form NAME=VALUE
! The buffer must be filled and end with the null character.
CALL System_Initenv()
buf = " "
buf(n + 1) = C_NULL_CHAR
CALL C_Readenv(buf)
CALL OK(ANY(buf .EQ. "="), "C_Readenv: NAME=VALUE")
CALL OK(ANY(buf(1:n) .EQ. C_NULL_CHAR), "C_Readenv: null character")
END PROGRAM main
