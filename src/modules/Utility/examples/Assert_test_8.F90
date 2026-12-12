!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: A failing Assert gives an exit status that is not 0
!
! A failing Assert stops the program in a debug build. So the test runs
! itself again, with the number of a case as argument, and checks the exit
! status. Assert does nothing in a release build; then the case stops
! itself with an error status, so the test is valid for any build.

PROGRAM main
USE AssertUtility, ONLY: Assert
USE GlobalData, ONLY: DFP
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
  CALL OK(ExitStatus("5") .NE. 0, "shape of a rank-2 array")
  CALL OK(ExitStatus("6") .NE. 0, "shape of a rank-3 array")
  CALL OK(ExitStatus("7") .NE. 0, "shape of a rank-4 array")
END IF

CONTAINS

! Run one case
SUBROUTINE RunCase(n)
  INTEGER(I4B), INTENT(IN) :: n
  CHARACTER(*), PARAMETER :: msg = "wrong", file = "Assert_test_8.F90", &
                             routine = "RunCase"
  REAL(DFP) :: a2(2, 2), a3(2, 2, 2), a4(2, 2, 2, 2)

  a2 = 0.0_DFP
  a3 = 0.0_DFP
  a4 = 0.0_DFP

  SELECT CASE (n)
  CASE (1)
    CALL Assert(1, 2, msg, file, 1, routine)
  CASE (2)
    CALL Assert(1, 1, 2, msg, file, 1, routine)
  CASE (3)
    CALL Assert(1, 1, 1, 2, msg, file, 1, routine)
  CASE (4)
    CALL Assert([1, 1, 2], msg, file, 1, routine)
  CASE (5)
    CALL Assert(a2, [2, 3], msg, file, 1, routine)
  CASE (6)
    CALL Assert(a3, [2, 2, 3], msg, file, 1, routine)
  CASE (7)
    CALL Assert(a4, [2, 2, 2, 3], msg, file, 1, routine)
  CASE DEFAULT
    PRINT *, "invalid case"
  END SELECT

  ERROR STOP "release build: Assert does nothing"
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
