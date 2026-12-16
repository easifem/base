!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: testline does not write blanks at the end of the line

PROGRAM main
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: test_unit
USE Test_Method, ONLY: testline
USE Test_Method, ONLY: tests
USE Test_Method, ONLY: todo
IMPLICIT NONE

INTEGER :: iunit, savedUnit, savedTests

savedUnit = test_unit
savedTests = tests
OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
test_unit = iunit
tests = 0

CALL testline(.TRUE., "", "", "", "")
CALL testline(.TRUE., "good  ", "", "", "")
CALL testline(.FALSE., "bad", "", "", "")
CALL todo("later")
CALL testline(.TRUE., "good", "", "", "")

test_unit = savedUnit
tests = savedTests
REWIND (iunit)

! Test 1: the length of each line is the length of its text
CALL CheckLine("ok 1", "no name")
CALL CheckLine("ok 2 - good", "a name with blanks at the end")
CALL CheckLine("not ok 3 - bad", "failed test")
CALL CheckLine("ok 4 - good # TODO: later", "TODO mark")

CLOSE (iunit)

CONTAINS

! Reads the next line, and compares its text and its length
SUBROUTINE CheckLine(expected, msg)
  CHARACTER(*), INTENT(IN) :: expected
  !! expected line, without blanks at the end
  CHARACTER(*), INTENT(IN) :: msg
  !! test name

  CHARACTER(200) :: aline
  INTEGER :: lineLength, ios

  aline = ""
  READ (iunit, "(A)", ADVANCE="NO", SIZE=lineLength, IOSTAT=ios) aline
  CALL OK(IS_IOSTAT_EOR(ios), msg//": line is complete")
  CALL OK(aline .EQ. expected, msg//": text")
  CALL OK(lineLength .EQ. LEN(expected), msg//": length")
END SUBROUTINE CheckLine

END PROGRAM main
