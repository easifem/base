!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing System_Clearenv with an entry that cannot be removed

! The C variable `environ` must be bound in a module
MODULE EnvironTable
USE ISO_C_BINDING, ONLY: C_PTR
IMPLICIT NONE
PRIVATE
PUBLIC :: environ
TYPE(C_PTR), BIND(C, name="environ") :: environ
!! the C table of environment entries
END MODULE EnvironTable

PROGRAM main
USE EnvironTable, ONLY: environ
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE ISO_C_BINDING, ONLY: C_NULL_PTR
USE ISO_C_BINDING, ONLY: C_PTR
USE SystemEnvironment_Method, ONLY: System_Clearenv
USE SystemEnvironment_Method, ONLY: System_Readenv
USE SystemInterface, ONLY: System_Initenv
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: noEquals = "EASIFEM_NO_EQUALS"
CHARACTER(kind=C_CHAR), TARGET :: entry(LEN(noEquals) + 1)
TYPE(C_PTR), TARGET :: table(2)
TYPE(C_PTR) :: saved
CHARACTER(:), ALLOCATABLE :: string
INTEGER :: ierr
INTEGER :: i

! An environment with one entry without "=", as execve can give
DO i = 1, LEN(noEquals)
  entry(i) = noEquals(i:i)
END DO
entry(LEN(noEquals) + 1) = C_NULL_CHAR
table(1) = C_LOC(entry)
table(2) = C_NULL_PTR

saved = environ
environ = C_LOC(table)

! Test 1: the entry cannot be removed, so ierr is not 0 (no endless loop)
CALL System_Clearenv(ierr)
CALL OK(ierr .NE. 0, "System_Clearenv: ierr for an entry without =")

! Test 2: the entry stays in the environment
CALL System_Initenv()
string = System_Readenv()
CALL OK(string .EQ. noEquals, "System_Clearenv: entry stays")

environ = saved
CALL System_Initenv()
END PROGRAM main
