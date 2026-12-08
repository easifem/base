!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: bail_out(msg), skip_all(msg) and skip(0) stop the program
!
! The program runs itself with a mode as argument, because these routines
! stop the program.

PROGRAM main
USE Test_Method, ONLY: bail_out
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: skip
USE Test_Method, ONLY: skip_all
USE Test_Method, ONLY: test_unit
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
  "/tmp/easifemBase_bail_out_test_1.txt"
CHARACTER(16) :: mode
INTEGER :: nlines
CHARACTER(200) :: lines(5)

CALL GET_COMMAND_ARGUMENT(1, mode)
IF (mode .NE. "") THEN
  CALL RunChild()
  STOP
END IF

! Test 1: bail_out
CALL RunMode("bail")
CALL OK(nlines .EQ. 1, "bail_out() stops the program")
CALL OK(lines(1) .EQ. "Bail out!", "bail_out()")

CALL RunMode("bailmsg")
CALL OK(nlines .EQ. 1, "bail_out(msg) stops the program")
CALL OK(lines(1) .EQ. "Bail out! no database", "bail_out(msg)")

! Test 2: skip_all
CALL RunMode("skipall")
CALL OK(nlines .EQ. 1, "skip_all() stops the program")
CALL OK(lines(1) .EQ. "1..0 # Skipped all", "skip_all()")

CALL RunMode("skipallmsg")
CALL OK(nlines .EQ. 1, "skip_all(msg) stops the program")
CALL OK(lines(1) .EQ. "1..0 # Skipped: no database", "skip_all(msg)")

! Test 3: skip of zero tests bails out
CALL RunMode("skipzero")
CALL OK(nlines .EQ. 1, "skip(0) stops the program")
CALL OK(lines(1) .EQ. "Bail out! Skipped non-positive number of tests", &
        "skip(0)")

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
  CASE ("skipall")
    CALL skip_all()
  CASE ("skipallmsg")
    CALL skip_all("no database")
  CASE ("skipzero")
    CALL skip(0)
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
