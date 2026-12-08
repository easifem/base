!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: done_testing() without tests calls bail_out
!
! The program runs itself with a mode as argument, because done_testing
! can stop the program. It checks the exit status and the first output
! line of the child.

PROGRAM main
USE Test_Method, ONLY: done_testing
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: test_unit
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
  "/tmp/easifemBase_done_testing_test_3.txt"
CHARACTER(16) :: mode
CHARACTER(200) :: line1
INTEGER :: status

CALL GET_COMMAND_ARGUMENT(1, mode)
IF (mode .NE. "") THEN
  CALL RunChild()
  STOP
END IF

! Test 1: done_testing() without tests bails out
CALL RunMode("notests", status, line1)
CALL OK(status .NE. 0, "no tests: exit status is not zero")
CALL OK(line1 .EQ. "Bail out! No tests run", "no tests: bail out line")

! Test 2: done_testing() after one test writes the plan
CALL RunMode("onetest", status, line1)
CALL OK(status .EQ. 0, "one test: exit status is zero")
CALL OK(line1 .EQ. "ok 1 - first", "one test: test line")

CALL done_testing()

CONTAINS

! Runs the case given by mode and writes its output to filename
SUBROUTINE RunChild()
  OPEN (NEWUNIT=test_unit, FILE=filename, STATUS="REPLACE", &
        ACTION="WRITE")
  SELECT CASE (mode)
  CASE ("notests")
    CALL done_testing()
  CASE ("onetest")
    CALL OK(.TRUE., "first")
    CALL done_testing()
  CASE DEFAULT
    WRITE (test_unit, "(A)") "UNKNOWN MODE"
  END SELECT
  WRITE (test_unit, "(A)") "NOT STOPPED"
  CLOSE (test_unit)
END SUBROUTINE RunChild

! Runs this program with the given mode; returns exit status and line 1
SUBROUTINE RunMode(amode, exitstatus, firstline)
  CHARACTER(*), INTENT(IN) :: amode
  INTEGER, INTENT(OUT) :: exitstatus
  CHARACTER(200), INTENT(OUT) :: firstline
  CHARACTER(1024) :: exe
  CHARACTER(200) :: iomsg
  INTEGER :: iunit, ios

  CALL GET_COMMAND_ARGUMENT(0, exe)
  exitstatus = 0
  firstline = ""
  CALL EXECUTE_COMMAND_LINE('"'//TRIM(exe)//'" '//amode//' 2>/dev/null', &
                            EXITSTAT=exitstatus)

  OPEN (NEWUNIT=iunit, FILE=filename, STATUS="OLD", ACTION="READ", &
        IOSTAT=ios, IOMSG=iomsg)
  IF (ios .NE. 0) RETURN
  READ (iunit, "(A)", IOSTAT=ios, IOMSG=iomsg) firstline
  IF (ios .NE. 0) firstline = ""
  CLOSE (iunit, STATUS="DELETE")
END SUBROUTINE RunMode

END PROGRAM main
