!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing System_Readenv without a call to System_Initenv

PROGRAM main
USE SystemEnvironment_Method, ONLY: System_Putenv
USE SystemEnvironment_Method, ONLY: System_Readenv
USE SystemInterface, ONLY: System_Initenv
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(:), ALLOCATABLE :: first
CHARACTER(:), ALLOCATABLE :: again

! The environment is not empty, so the first entry is not blank
CALL System_Putenv("EASIFEM_READENV_TEST2=1")

! Test 1: the first call without System_Initenv returns the first entry
first = System_Readenv()
CALL OK(INDEX(first, "=") .GT. 0, "System_Readenv: no System_Initenv")

! Test 2: it is the same entry as after System_Initenv
CALL System_Initenv()
again = System_Readenv()
CALL OK(first .EQ. again, "System_Readenv: same first entry")
END PROGRAM main
