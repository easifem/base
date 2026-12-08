!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: plan(tests) stops the program for zero, negative or second plan
!
! The program runs itself with a mode as argument, because plan stops the
! program in these cases.

PROGRAM main
USE Test_Method, ONLY: done_testing
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: plan
USE Test_Method, ONLY: test_unit
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "/tmp/easifemBase_plan_test_2.txt"
CHARACTER(16) :: mode
INTEGER :: nlines
CHARACTER(200) :: lines(5)

CALL GET_COMMAND_ARGUMENT(1, mode)
IF (mode .NE. "") THEN
  CALL RunChild()
  STOP
END IF

! Test 1: a plan with zero tests writes 1..0
CALL RunMode("zero")
CALL OK(nlines .EQ. 1, "plan(0) stops the program")
CALL OK(lines(1) .EQ. "1..0", "plan(0) writes 1..0")

! Test 2: a negative plan bails out
CALL RunMode("negative")
CALL OK(nlines .EQ. 1, "plan(-1) stops the program")
CALL OK(lines(1) .EQ. "Bail out! A plan with a negative number of tests", &
        "plan(-1) bails out")

! Test 3: a second plan bails out
CALL RunMode("twice")
CALL OK(nlines .EQ. 2, "a second plan stops the program")
CALL OK(lines(1) .EQ. "1..2", "first plan")
CALL OK(lines(2) .EQ. "Bail out! More than one plan in test output", &
        "a second plan bails out")

! Test 4: done_testing(howmany) after plan is a second plan
CALL RunMode("done")
CALL OK(nlines .EQ. 2, "done_testing(5) after plan stops the program")
CALL OK(lines(2) .EQ. "Bail out! More than one plan in test output", &
        "done_testing(5) after plan bails out")

CONTAINS

! Runs the case given by mode and writes its output to filename
SUBROUTINE RunChild()
  OPEN (NEWUNIT=test_unit, FILE=filename, STATUS="REPLACE", &
        ACTION="WRITE")
  SELECT CASE (mode)
  CASE ("zero")
    CALL plan(0)
  CASE ("negative")
    CALL plan(-1)
  CASE ("twice")
    CALL plan(2)
    CALL plan(2)
  CASE ("done")
    CALL plan(2)
    CALL done_testing(5)
  CASE DEFAULT
    WRITE (test_unit, "(A)") "UNKNOWN MODE"
  END SELECT
  WRITE (test_unit, "(A)") "NOT STOPPED"
END SUBROUTINE RunChild

! Runs this program with the given mode and reads its output
SUBROUTINE RunMode(amode)
  CHARACTER(*), INTENT(IN) :: amode
  CHARACTER(1024) :: exe
  CHARACTER(200) :: aline
  INTEGER :: iunit, ios

  CALL GET_COMMAND_ARGUMENT(0, exe)
  ! bail_out ends with ERROR STOP, which writes to stderr; hide it
  CALL EXECUTE_COMMAND_LINE('"'//TRIM(exe)//'" '//amode//' 2>/dev/null', &
                            EXITSTAT=ios)

  lines = ""
  nlines = 0
  OPEN (NEWUNIT=iunit, FILE=filename, STATUS="OLD", ACTION="READ", &
        IOSTAT=ios)
  IF (ios .NE. 0) RETURN
  DO
    READ (iunit, "(A)", IOSTAT=ios) aline
    IF (ios .NE. 0 .OR. nlines .EQ. SIZE(lines)) EXIT
    nlines = nlines + 1
    lines(nlines) = aline
  END DO
  CLOSE (iunit, STATUS="DELETE")
END SUBROUTINE RunMode

END PROGRAM main
