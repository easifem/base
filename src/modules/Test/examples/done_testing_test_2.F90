!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: done_testing(howmany) writes the given number of tests

PROGRAM main
USE Test_Method, ONLY: done_testing
USE Test_Method, ONLY: OK
USE Test_Method, ONLY: test_unit
IMPLICIT NONE

! Test 1: the plan line shows howmany
BLOCK
  INTEGER :: iunit, saved
  CHARACTER(80) :: aline

  saved = test_unit
  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  test_unit = iunit
  CALL done_testing(4)
  test_unit = saved

  REWIND (iunit)
  READ (iunit, "(A)") aline
  CLOSE (iunit)

  CALL OK(aline .EQ. "1..4", "plan line")
END BLOCK

END PROGRAM main
