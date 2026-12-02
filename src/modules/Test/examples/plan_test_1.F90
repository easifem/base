!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: plan(tests) at the start of the test output

PROGRAM main
USE Test_Method, ONLY: done_testing
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: plan
USE Test_Method, ONLY: test_unit
IMPLICIT NONE

! Test 1: plan writes the plan line, done_testing does not repeat it
BLOCK
  INTEGER :: iunit, saved, ios
  CHARACTER(80) :: line1, line2

  saved = test_unit
  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  test_unit = iunit
  CALL plan(3)
  CALL done_testing()
  test_unit = saved

  REWIND (iunit)
  READ (iunit, "(A)") line1
  READ (iunit, "(A)", IOSTAT=ios) line2
  CLOSE (iunit)

  CALL OK(line1 .EQ. "1..3", "plan line")
  CALL OK(ios .NE. 0, "done_testing writes nothing after plan")
END BLOCK

END PROGRAM main
