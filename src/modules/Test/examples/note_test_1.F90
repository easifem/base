!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: note(msg) and diago(msg) write comment lines

PROGRAM main
USE Test_Method, ONLY: diago
USE Test_Method, ONLY: diago_unit
USE Test_Method, ONLY: note
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: test_unit
IMPLICIT NONE

! Test 1: note writes to test_unit, diago writes to diago_unit
BLOCK
  INTEGER :: unit1, unit2, saved(2)
  CHARACTER(80) :: noteLine, diagoLine

  saved = [test_unit, diago_unit]
  OPEN (NEWUNIT=unit1, STATUS="SCRATCH", ACTION="READWRITE")
  OPEN (NEWUNIT=unit2, STATUS="SCRATCH", ACTION="READWRITE")
  test_unit = unit1
  diago_unit = unit2
  CALL note("a note  ")
  CALL diago("a diagnostic  ")
  test_unit = saved(1)
  diago_unit = saved(2)

  REWIND (unit1)
  READ (unit1, "(A)") noteLine
  CLOSE (unit1)

  REWIND (unit2)
  READ (unit2, "(A)") diagoLine
  CLOSE (unit2)

  CALL OK(noteLine .EQ. "# a note", "note")
  CALL OK(diagoLine .EQ. "# a diagnostic", "diago")
END BLOCK

! Test 2: leading blanks stay, an empty message gives an empty comment
BLOCK
  INTEGER :: unit1, saved
  CHARACTER(80) :: line1, line2

  saved = test_unit
  OPEN (NEWUNIT=unit1, STATUS="SCRATCH", ACTION="READWRITE")
  test_unit = unit1
  CALL note("  indented")
  CALL note("")
  test_unit = saved

  REWIND (unit1)
  READ (unit1, "(A)") line1
  READ (unit1, "(A)") line2
  CLOSE (unit1)

  CALL OK(line1 .EQ. "#   indented", "leading blanks stay")
  CALL OK(line2 .EQ. "#", "empty message")
END BLOCK

END PROGRAM main
