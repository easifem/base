!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Initenv

PROGRAM main
USE SystemEnvironment_Method, ONLY: System_Putenv
USE SystemEnvironment_Method, ONLY: System_Readenv
USE SystemInterface, ONLY: System_Initenv
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(:), ALLOCATABLE :: first, again

! the environment table has at least one entry
CALL System_Putenv("EASIFEM_INITENV_TEST=1")

! Test 1: reading starts at the first entry
CALL System_Initenv()
first = System_Readenv()
CALL OK(INDEX(first, "=") .GT. 0, "System_Initenv: first entry")

! Test 2: a second call goes back to the first entry
again = System_Readenv()
CALL System_Initenv()
again = System_Readenv()
CALL OK(first .EQ. again, "System_Initenv: back to the first entry")
END PROGRAM main
