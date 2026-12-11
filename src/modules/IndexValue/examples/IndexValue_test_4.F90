!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: IndexValue(indx, val) when val and indx have different sizes
!
! If `val` is shorter than `indx`, a debug build of the library stops. So
! the program runs itself again, with one argument, to make the wrong call.

PROGRAM main
USE BaseType, ONLY: IndexValue_
USE GlobalData, ONLY: DFP
USE IndexValue_Method, ONLY: IndexValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
CHARACTER(*), PARAMETER :: errmsg = "SIZE(Val) is less than SIZE(Indx)"

IF (COMMAND_ARGUMENT_COUNT() .GT. 0) THEN
  CALL WrongCall()
  STOP
END IF

! Test 1: extra entries of val are ignored
BLOCK
  TYPE(IndexValue_), ALLOCATABLE :: obj(:)

  obj = IndexValue([4, 2], [0.5_DFP, -1.5_DFP, 3.0_DFP])
  CALL OK(SIZE(obj) .EQ. 2, "longer val: size is SIZE(indx)")
  CALL OK(ALL(obj%indx .EQ. [4, 2]), "longer val: indx")
  CALL OK(ALL(ABS(obj%val - [0.5_DFP, -1.5_DFP]) .LT. tol), &
          "longer val: val")
END BLOCK

! Test 2: a short val stops the program with its own message
CALL CheckStop()

CONTAINS

!> Calls IndexValue with fewer values than indices
SUBROUTINE WrongCall()
  TYPE(IndexValue_), ALLOCATABLE :: obj(:)

  obj = IndexValue([1, 2, 3], [1.0_DFP, 2.0_DFP])
  PRINT *, SIZE(obj), obj%val
END SUBROUTINE WrongCall

!> Runs the wrong call in a child process and checks the error message
SUBROUTINE CheckStop()
  CHARACTER(1024) :: executable, line, iomessage
  CHARACTER(160) :: logfile
  CHARACTER(16) :: stamp
  INTEGER :: status, commandStatus, unit, ios, tick
  LOGICAL :: found

  CALL GET_COMMAND_ARGUMENT(0, executable)
  CALL SYSTEM_CLOCK(tick)
  WRITE (stamp, '(I0)') tick
  logfile = "/tmp/easifem-IndexValue_test_4-"//TRIM(stamp)

  status = 0
  iomessage = ""
  CALL EXECUTE_COMMAND_LINE('"'//TRIM(executable)//'" 1 > "'// &
                            TRIM(logfile)//'" 2>&1', exitstat=status, &
                            cmdstat=commandStatus, cmdmsg=iomessage)

  found = .FALSE.
  OPEN (NEWUNIT=unit, file=TRIM(logfile), status="old", &
        action="read", iostat=ios, iomsg=iomessage)
  IF (ios .EQ. 0) THEN
    scanLog: DO
      READ (unit, '(A)', iostat=ios, iomsg=iomessage) line
      IF (ios .NE. 0) EXIT scanLog
      IF (INDEX(line, errmsg) .GT. 0) found = .TRUE.
    END DO scanLog
    CLOSE (unit, status="delete")
  END IF

  CALL OK(commandStatus .EQ. 0 .AND. status .NE. 0 .AND. found, &
          "shorter val: "//errmsg)
END SUBROUTINE CheckStop

END PROGRAM main
