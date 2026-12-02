!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Readenv

PROGRAM main
USE SystemEnvironment_Method, ONLY: System_Clearenv
USE SystemEnvironment_Method, ONLY: System_Putenv
USE SystemEnvironment_Method, ONLY: System_Readenv
USE SystemInterface, ONLY: System_Initenv
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(:), ALLOCATABLE :: string
INTEGER :: n
LOGICAL :: hasA, hasB

CALL System_Clearenv()
CALL System_Putenv("EASIFEM_READENV_A=one")
CALL System_Putenv("EASIFEM_READENV_B=two")

! Test 1: reads all entries; a blank string marks the end
n = 0
hasA = .FALSE.
hasB = .FALSE.
CALL System_Initenv()
DO
  string = System_Readenv()
  IF (string .EQ. "") EXIT
  n = n + 1
  IF (string .EQ. "EASIFEM_READENV_A=one") hasA = .TRUE.
  IF (string .EQ. "EASIFEM_READENV_B=two") hasB = .TRUE.
END DO
CALL OK(n .EQ. 2, "System_Readenv: number of entries")
CALL OK(hasA .AND. hasB, "System_Readenv: entries")

! Test 2: after the end, reading starts again at the first entry
string = System_Readenv()
CALL OK(INDEX(string, "EASIFEM_READENV_") .EQ. 1, &
        "System_Readenv: starts again")

! Test 3: a value longer than 4096 characters
CALL System_Clearenv()
CALL System_Putenv("EASIFEM_READENV_C="//REPEAT("x", 5000))
CALL System_Initenv()
string = System_Readenv()
CALL OK(LEN(string) .EQ. LEN("EASIFEM_READENV_C=") + 5000, &
        "System_Readenv: long value")
END PROGRAM main
