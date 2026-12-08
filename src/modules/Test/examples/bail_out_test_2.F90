!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: bail_out stops the program with a non-zero exit status
!
! The program runs itself with a mode as argument, because these routines
! stop the program. It checks the exit status of the child.

PROGRAM main
USE Test_Method, ONLY: bail_out
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: plan
USE Test_Method, ONLY: skip
USE Test_Method, ONLY: skip_all
USE Test_Method, ONLY: test_unit
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
  "/tmp/easifemBase_bail_out_test_2.txt"
CHARACTER(16) :: mode
INTEGER :: status

CALL GET_COMMAND_ARGUMENT(1, mode)
IF (mode .NE. "") THEN
  CALL RunChild()
  STOP
END IF

! Test 1: bail_out gives a non-zero exit status
CALL RunMode("bail", status)
CALL OK(status .NE. 0, "bail_out(): exit status is not zero")

CALL RunMode("bailmsg", status)
CALL OK(status .NE. 0, "bail_out(msg): exit status is not zero")

! Test 2: callers of bail_out give a non-zero exit status
CALL RunMode("plannegative", status)
CALL OK(status .NE. 0, "plan(-1): exit status is not zero")

CALL RunMode("skipzero", status)
CALL OK(status .NE. 0, "skip(0): exit status is not zero")

! Test 3: skip_all is not an error
CALL RunMode("skipall", status)
CALL OK(status .EQ. 0, "skip_all(): exit status is zero")

CONTAINS

! Runs the case given by mode and writes its output to filename
SUBROUTINE RunChild()
  OPEN (NEWUNIT=test_unit, FILE=filename, STATUS="REPLACE", &
        ACTION="WRITE")
  SELECT CASE (mode)
  CASE ("bail")
    CALL bail_out()
  CASE ("bailmsg")
    CALL bail_out("no database")
  CASE ("plannegative")
    CALL plan(-1)
  CASE ("skipzero")
    CALL skip(0)
  CASE ("skipall")
    CALL skip_all()
  CASE DEFAULT
    WRITE (test_unit, "(A)") "UNKNOWN MODE"
  END SELECT
  WRITE (test_unit, "(A)") "NOT STOPPED"
END SUBROUTINE RunChild

! Runs this program with the given mode and returns its exit status
SUBROUTINE RunMode(amode, exitstatus)
  CHARACTER(*), INTENT(IN) :: amode
  INTEGER, INTENT(OUT) :: exitstatus
  CHARACTER(1024) :: exe
  CHARACTER(200) :: iomsg
  INTEGER :: iunit, ios

  CALL GET_COMMAND_ARGUMENT(0, exe)
  exitstatus = 0
  CALL EXECUTE_COMMAND_LINE('"'//TRIM(exe)//'" '//amode//' 2>/dev/null', &
                            EXITSTAT=exitstatus)

  OPEN (NEWUNIT=iunit, FILE=filename, STATUS="OLD", ACTION="READ", &
        IOSTAT=ios, IOMSG=iomsg)
  IF (ios .EQ. 0) CLOSE (iunit, STATUS="DELETE")
END SUBROUTINE RunMode

END PROGRAM main
