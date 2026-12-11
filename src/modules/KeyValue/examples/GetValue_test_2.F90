!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: GetValue stops in debug builds when the rank or kind is wrong

PROGRAM main
USE BaseType, ONLY: KeyValue_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE KeyValue_Method, ONLY: ASSIGNMENT(=)
USE KeyValue_Method, ONLY: GetValue
USE KeyValue_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: tCases = 12
REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
CHARACTER(16) :: argument
INTEGER(I4B) :: mode

! A wrong call stops the program. So the test runs itself again, with the
! number of the wrong call as the argument.
IF (COMMAND_ARGUMENT_COUNT() .GT. 0) THEN
  CALL GET_COMMAND_ARGUMENT(1, argument)
  READ (argument, *) mode
  CALL WrongCall(mode)
  STOP
END IF

! Test 1: an integer entry can be read as real
BLOCK
  TYPE(KeyValue_) :: obj
  REAL(DFP) :: x
  REAL(DFP), ALLOCATABLE :: vec(:), mat(:, :)

  CALL Initiate(obj, "n", 7_I4B)
  x = obj
  CALL OK(ABS(x - 7.0_DFP) .LT. tol, "integer scalar read as real")

  CALL Initiate(obj, "iv", [4_I4B, 5_I4B])
  CALL GetValue(vec, obj)
  CALL OK(ALL(ABS(vec - [4.0_DFP, 5.0_DFP]) .LT. tol), &
          "integer vector read as real")

  CALL Initiate(obj, "im", RESHAPE([1_I4B, 2_I4B], [1, 2]))
  CALL GetValue(mat, obj)
  CALL OK(ALL(SHAPE(mat) .EQ. [1, 2]), "integer matrix read as real")
END BLOCK

! Test 2: each wrong call stops with its own message
BLOCK
  CHARACTER(32) :: msg(tCases)
  INTEGER(I4B) :: ii

  msg(1:2) = "value is not allocated"
  msg(3:9) = "rank does not match DataType"
  msg(10:12) = "real value is read as integer"

  DO ii = 1, tCases
    CALL CheckStop(ii, TRIM(msg(ii)))
  END DO
END BLOCK

CONTAINS

!> Makes the wrong call number `icase`
SUBROUTINE WrongCall(icase)
  INTEGER(I4B), INTENT(IN) :: icase
  !! number of the wrong call
  TYPE(KeyValue_) :: obj
  REAL(DFP) :: x
  REAL(DFP), ALLOCATABLE :: vec(:), mat(:, :)
  INTEGER(I4B) :: n
  INTEGER(I4B), ALLOCATABLE :: ivec(:), imat(:, :)

  SELECT CASE (icase)
  CASE (1)
    CALL GetValue(x, obj)
  CASE (2)
    CALL GetValue(n, obj)
  CASE (3)
    CALL Initiate(obj, "v", [1.0_DFP, 2.0_DFP])
    x = obj
  CASE (4)
    CALL Initiate(obj, "m", RESHAPE([1.0_DFP, 2.0_DFP], [1, 2]))
    CALL GetValue(vec, obj)
  CASE (5)
    CALL Initiate(obj, "v", [1.0_DFP, 2.0_DFP])
    CALL GetValue(mat, obj)
  CASE (6)
    CALL Initiate(obj, "iv", [1_I4B, 2_I4B])
    n = obj
  CASE (7)
    CALL Initiate(obj, "im", RESHAPE([1_I4B, 2_I4B], [1, 2]))
    CALL GetValue(ivec, obj)
  CASE (8)
    CALL Initiate(obj, "iv", [1_I4B, 2_I4B])
    CALL GetValue(imat, obj)
  CASE (9)
    CALL Initiate(obj, "iv", [1_I4B, 2_I4B])
    CALL GetValue(x, obj)
  CASE (10)
    CALL Initiate(obj, "y", 2.7_DFP)
    n = obj
  CASE (11)
    CALL Initiate(obj, "v", [1.5_DFP, 2.5_DFP])
    CALL GetValue(ivec, obj)
  CASE (12)
    CALL Initiate(obj, "m", RESHAPE([1.5_DFP, 2.5_DFP], [1, 2]))
    CALL GetValue(imat, obj)
  CASE DEFAULT
    ERROR STOP "invalid test mode"
  END SELECT
END SUBROUTINE WrongCall

!> Tests that the wrong call number `icase` stops with the message `msg`
SUBROUTINE CheckStop(icase, msg)
  INTEGER(I4B), INTENT(IN) :: icase
  !! number of the wrong call
  CHARACTER(*), INTENT(IN) :: msg
  !! expected part of the error message
  CHARACTER(1024) :: executable, line, iomessage
  CHARACTER(160) :: logfile
  CHARACTER(16) :: amode, stamp
  INTEGER :: status, commandStatus, unit, ios, tick
  LOGICAL :: found

  CALL GET_COMMAND_ARGUMENT(0, executable)
  CALL SYSTEM_CLOCK(tick)
  WRITE (stamp, '(I0)') tick
  WRITE (amode, '(I0)') icase
  logfile = "/tmp/easifem-914-"//TRIM(stamp)//"-"//TRIM(amode)

  status = 0
  CALL EXECUTE_COMMAND_LINE('"'//TRIM(executable)//'" '//TRIM(amode)// &
                            ' > "'//TRIM(logfile)//'" 2>&1', &
                            exitstat=status, cmdstat=commandStatus, &
                            cmdmsg=iomessage)

  found = .FALSE.
  OPEN (NEWUNIT=unit, file=TRIM(logfile), status="old", &
        action="read", iostat=ios, iomsg=iomessage)
  IF (ios .EQ. 0) THEN
    scanLog: DO
      READ (unit, '(A)', iostat=ios, iomsg=iomessage) line
      IF (ios .NE. 0) EXIT scanLog
      IF (INDEX(line, msg) .GT. 0) found = .TRUE.
    END DO scanLog
    CLOSE (unit, status="delete")
  END IF

  CALL OK(commandStatus .EQ. 0 .AND. status .NE. 0 .AND. found, &
          "wrong call "//TRIM(amode)//": "//msg)
END SUBROUTINE CheckStop

END PROGRAM main
