!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: A failing command gives an exit status that is not 0
!
! A failing command stops the program. So the test runs itself again, with
! the command as argument, and checks the exit status.

PROGRAM main
USE MiscUtility, ONLY: ExecuteCommand
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(64) :: arg

IF (COMMAND_ARGUMENT_COUNT() .GT. 0) THEN
  CALL GET_COMMAND_ARGUMENT(1, arg)
  CALL ExecuteCommand(TRIM(arg), "ExecuteCommand_test_2")
ELSE
  ! Test 1: a command that works
  CALL OK(ExitStatus("true") .EQ. 0, "true does not stop")

  ! Test 2: a command that fails
  CALL OK(ExitStatus("false") .NE. 0, "false gives an error status")

  ! Test 3: a command that does not exist
  CALL OK(ExitStatus("no_such_command_xyz") .NE. 0, &
          "missing command gives an error status")
END IF

CONTAINS

! Run this program again with one argument
FUNCTION ExitStatus(cmd) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: cmd
  INTEGER :: ans
  CHARACTER(:), ALLOCATABLE :: exe
  INTEGER :: length
  CALL GET_COMMAND_ARGUMENT(0, length=length)
  ALLOCATE (CHARACTER(length) :: exe)
  CALL GET_COMMAND_ARGUMENT(0, exe)
  ans = 0
  CALL EXECUTE_COMMAND_LINE('"'//exe//'" '//cmd//' > /dev/null 2>&1', &
                            exitstat=ans)
END FUNCTION ExitStatus

END PROGRAM main
