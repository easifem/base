!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Assert_Eq returns the first value on mismatch in release builds
!
! A failing Assert_Eq stops the program in a debug build. So the test runs
! itself again, with the number of a case as argument, and checks the exit
! status. The exit status of a case is:
!
! - 1 if Assert_Eq stops the program (debug build)
! - 0 if Assert_Eq returns the first value (release build)
! - 3 if Assert_Eq returns any other value

PROGRAM main
USE AssertUtility, ONLY: Assert_Eq
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(16) :: arg
INTEGER(I4B) :: n

IF (COMMAND_ARGUMENT_COUNT() .GT. 0) THEN
  CALL GET_COMMAND_ARGUMENT(1, arg)
  READ (arg, *) n
  CALL RunCase(n)
ELSE
  ! Test 1: two integers
  CALL OK(IsValid("1"), "two integers")
  ! Test 2: three integers
  CALL OK(IsValid("2"), "three integers")
  ! Test 3: four integers
  CALL OK(IsValid("3"), "four integers")
  ! Test 4: vector of integers
  CALL OK(IsValid("4"), "vector of integers")
END IF

CONTAINS

! Run one case
SUBROUTINE RunCase(n)
  INTEGER(I4B), INTENT(IN) :: n
  INTEGER(I4B), PARAMETER :: a = 12345, b = 678
  INTEGER(I4B) :: ans

  ans = 0
  SELECT CASE (n)
  CASE (1)
    ans = Assert_Eq(a, b, "RunCase")
  CASE (2)
    ans = Assert_Eq(a, a, b, "RunCase")
  CASE (3)
    ans = Assert_Eq(a, a, a, b, "RunCase")
  CASE (4)
    ans = Assert_Eq([a, a, b], "RunCase")
  CASE DEFAULT
    PRINT *, "invalid case"
  END SELECT

  IF (ans .NE. a) ERROR STOP 3
END SUBROUTINE RunCase

! Run one case in a new process and check its exit status
FUNCTION IsValid(n) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: n
  LOGICAL :: ans
  CHARACTER(:), ALLOCATABLE :: exe
  INTEGER :: length, istat
  CALL GET_COMMAND_ARGUMENT(0, length=length)
  ALLOCATE (CHARACTER(length) :: exe)
  CALL GET_COMMAND_ARGUMENT(0, exe)
  istat = -1
  CALL EXECUTE_COMMAND_LINE('"'//exe//'" '//n//' > /dev/null 2>&1', &
                            exitstat=istat)
  ans = istat .EQ. 0 .OR. istat .EQ. 1
END FUNCTION IsValid

END PROGRAM main
