!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Arange stops with a message when the increment is zero
!
! A zero increment stops the program. So the test runs itself again, with
! the kind of the arguments as argument, and checks the exit status and
! the error message.

PROGRAM main
USE ArangeUtility, ONLY: Arange
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(16) :: arg

IF (COMMAND_ARGUMENT_COUNT() .GT. 0) THEN
  CALL GET_COMMAND_ARGUMENT(1, arg)
  CALL RunCase(TRIM(arg))
ELSE
  CALL OK(StopsWithMessage("int8"), "INT8, zero increment")
  CALL OK(StopsWithMessage("int16"), "INT16, zero increment")
  CALL OK(StopsWithMessage("int32"), "INT32, zero increment")
  CALL OK(StopsWithMessage("int64"), "INT64, zero increment")
  CALL OK(StopsWithMessage("real32"), "REAL32, zero increment")
  CALL OK(StopsWithMessage("real64"), "REAL64, zero increment")
END IF

CONTAINS

! Call Arange with a zero increment
SUBROUTINE RunCase(kindName)
  CHARACTER(*), INTENT(IN) :: kindName

  SELECT CASE (kindName)
  CASE ("int8")
    PRINT *, SIZE(Arange(1_INT8, 5_INT8, 0_INT8))
  CASE ("int16")
    PRINT *, SIZE(Arange(1_INT16, 5_INT16, 0_INT16))
  CASE ("int32")
    PRINT *, SIZE(Arange(1_INT32, 5_INT32, 0_INT32))
  CASE ("int64")
    PRINT *, SIZE(Arange(1_INT64, 5_INT64, 0_INT64))
  CASE ("real32")
    PRINT *, SIZE(Arange(1.0_REAL32, 5.0_REAL32, 0.0_REAL32))
  CASE ("real64")
    PRINT *, SIZE(Arange(1.0_REAL64, 5.0_REAL64, 0.0_REAL64))
  CASE DEFAULT
    PRINT *, "invalid case"
  END SELECT
END SUBROUTINE RunCase

! Run this program again; true if it stops with the error message
FUNCTION StopsWithMessage(kindName) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: kindName
  LOGICAL(LGT) :: ans
  CHARACTER(:), ALLOCATABLE :: exe, logfile
  CHARACTER(256) :: line, message
  CHARACTER(32) :: stamp
  INTEGER :: length, status, iunit, ios, tick

  CALL GET_COMMAND_ARGUMENT(0, length=length)
  ALLOCATE (CHARACTER(length) :: exe)
  CALL GET_COMMAND_ARGUMENT(0, exe)

  CALL SYSTEM_CLOCK(tick)
  WRITE (stamp, "(I0)") tick
  logfile = "/tmp/Arange_test_7-"//TRIM(stamp)//"-"//kindName

  status = 0
  CALL EXECUTE_COMMAND_LINE('"'//exe//'" '//kindName//' > "'// &
                            logfile//'" 2>&1', exitstat=status)

  ans = .FALSE.
  OPEN (NEWUNIT=iunit, file=logfile, status="old", action="read", &
        iostat=ios, iomsg=message)
  IF (ios .EQ. 0) THEN
    readLog: DO
      READ (iunit, "(A)", iostat=ios, iomsg=message) line
      IF (ios .NE. 0) EXIT readLog
      IF (INDEX(line, "increment is zero") .GT. 0) ans = .TRUE.
    END DO readLog
    CLOSE (iunit, status="delete")
  END IF

  ans = ans .AND. status .NE. 0
END FUNCTION StopsWithMessage

END PROGRAM main
