!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: A failing Assert_Eq gives an exit status that is not 0
!
! A failing Assert_Eq stops the program in a debug build. So the test runs
! itself again, with the number of a case as argument, and checks the exit
! status. Assert_Eq does not stop in a release build; then the case stops
! itself with an error status, so the test is valid for any build.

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
  CALL OK(ExitStatus("1") .NE. 0, "two integers")
  CALL OK(ExitStatus("2") .NE. 0, "three integers")
  CALL OK(ExitStatus("3") .NE. 0, "four integers")
  CALL OK(ExitStatus("4") .NE. 0, "vector of integers")
END IF

CONTAINS

! Run one case
SUBROUTINE RunCase(n)
  INTEGER(I4B), INTENT(IN) :: n
  INTEGER(I4B) :: ans

  ans = 0
  SELECT CASE (n)
  CASE (1)
    ans = Assert_Eq(1, 2, "RunCase")
  CASE (2)
    ans = Assert_Eq(1, 1, 2, "RunCase")
  CASE (3)
    ans = Assert_Eq(1, 1, 1, 2, "RunCase")
  CASE (4)
    ans = Assert_Eq([1, 1, 2], "RunCase")
  CASE DEFAULT
    PRINT *, "invalid case"
  END SELECT

  PRINT *, ans
  ERROR STOP "release build: Assert_Eq does not stop"
END SUBROUTINE RunCase

! Run this program again with one argument
FUNCTION ExitStatus(n) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: n
  INTEGER :: ans
  CHARACTER(:), ALLOCATABLE :: exe
  INTEGER :: length
  CALL GET_COMMAND_ARGUMENT(0, length=length)
  ALLOCATE (CHARACTER(length) :: exe)
  CALL GET_COMMAND_ARGUMENT(0, exe)
  ans = 0
  CALL EXECUTE_COMMAND_LINE('"'//exe//'" '//n//' > /dev/null 2>&1', &
                            exitstat=ans)
END FUNCTION ExitStatus

END PROGRAM main
