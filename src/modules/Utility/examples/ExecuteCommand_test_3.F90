!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: A missing command does not stop the program with exitStat

PROGRAM main
USE GlobalData, ONLY: I4B
USE MiscUtility, ONLY: ExecuteCommand
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: exitStat

! Test 1: a command that does not exist
exitStat = 0
CALL ExecuteCommand("no_such_command_xyz", "main", exitStat)
CALL OK(exitStat .NE. 0, "missing command sets exitStat")

! Test 2: a command that works
CALL ExecuteCommand("true", "main", exitStat)
CALL OK(exitStat .EQ. 0, "exitStat is 0 for a command that works")

! Test 3: a command that fails
CALL ExecuteCommand("exit 3", "main", exitStat)
CALL OK(exitStat .EQ. 3, "exitStat is the status of the command")
END PROGRAM main
