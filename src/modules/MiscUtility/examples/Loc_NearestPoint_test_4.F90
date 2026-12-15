!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: A wrong size of x gives an exit status that is not 0
!
! A wrong size stops the program. So the test runs itself again, with the
! size of x as argument, and checks the exit status.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MiscUtility, ONLY: Loc_NearestPoint
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(16) :: arg
REAL(DFP) :: points(2, 3), x(3)
INTEGER(I4B) :: n, id

IF (COMMAND_ARGUMENT_COUNT() .GT. 0) THEN
  CALL GET_COMMAND_ARGUMENT(1, arg)
  READ (arg, *) n
  points = 1.0_DFP
  x = 0.0_DFP
  id = Loc_NearestPoint(points, x(1:n))
  PRINT *, id
ELSE
  CALL OK(ExitStatus("2") .EQ. 0, "correct size does not stop")
  CALL OK(ExitStatus("3") .NE. 0, "wrong size gives an error status")
END IF

CONTAINS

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
