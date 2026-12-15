!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Assert_Eq with an empty vector
!
! Assert_Eq stops the program in a debug build when the vector is empty.
! So the test runs itself again, with one argument, and checks the exit
! status:
!
! - 1 if Assert_Eq stops the program (debug build)
! - 0 if Assert_Eq returns 0 (release build)
! - 3 if Assert_Eq returns a value read outside the vector
! - 2 if a bounds check of the compiler stops the program

PROGRAM main
USE AssertUtility, ONLY: Assert_Eq
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: nn(3), ans
CHARACTER(:), ALLOCATABLE :: exe
INTEGER :: length, istat

IF (COMMAND_ARGUMENT_COUNT() .GT. 0) THEN
  ! nn(2:1) is empty, the entries around it are 7
  nn = 7
  ans = Assert_Eq(nn(2:1), "Assert_Eq_test_8")
  IF (ans .NE. 0) ERROR STOP 3
ELSE
  CALL GET_COMMAND_ARGUMENT(0, length=length)
  ALLOCATE (CHARACTER(length) :: exe)
  CALL GET_COMMAND_ARGUMENT(0, exe)
  istat = -1
  CALL EXECUTE_COMMAND_LINE('"'//exe//'" 1 > /dev/null 2>&1', &
                            exitstat=istat)
  CALL OK(istat .EQ. 0 .OR. istat .EQ. 1, "Assert_Eq(nn) empty vector")
END IF

END PROGRAM main
