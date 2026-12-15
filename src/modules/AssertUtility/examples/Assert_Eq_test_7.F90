!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: The error message of Assert_Eq names the caller and the routine
!
! A failing Assert_Eq stops the program in a debug build. So the test runs
! itself again, with the number of a case as argument, and reads what the
! case prints. Assert_Eq does not stop in a release build; then the case
! exits with status 3, and there is no message to check.

PROGRAM main
USE AssertUtility, ONLY: Assert_Eq
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(16) :: arg
INTEGER(I4B) :: caseNum

IF (COMMAND_ARGUMENT_COUNT() .GT. 0) THEN
  CALL GET_COMMAND_ARGUMENT(1, arg)
  READ (arg, *) caseNum
  CALL RunCase(caseNum)
ELSE
  ! Test 1: two integers
  CALL CheckMessage("1", "assert_eq2", "n1= 1 n2= 2")
  ! Test 2: three integers
  CALL CheckMessage("2", "assert_eq3", "n1= 1 n2= 1 n3= 2")
  ! Test 3: four integers
  CALL CheckMessage("3", "assert_eq4", "n1= 1 n2= 1 n3= 1 n4= 2")
  ! Test 4: vector of integers
  CALL CheckMessage("4", "assert_eqn", "nn= 1, 1, 2")
END IF

CONTAINS

! Run one case
SUBROUTINE RunCase(n)
  INTEGER(I4B), INTENT(IN) :: n
  INTEGER(I4B) :: ans

  ans = 0
  SELECT CASE (n)
  CASE (1)
    ans = Assert_Eq(1_I4B, 2_I4B, "my caller")
  CASE (2)
    ans = Assert_Eq(1_I4B, 1_I4B, 2_I4B, "my caller")
  CASE (3)
    ans = Assert_Eq(1_I4B, 1_I4B, 1_I4B, 2_I4B, "my caller")
  CASE (4)
    ans = Assert_Eq([1_I4B, 1_I4B, 2_I4B], "my caller")
  CASE DEFAULT
    PRINT *, "invalid case"
  END SELECT

  PRINT *, ans
  ERROR STOP 3
END SUBROUTINE RunCase

! Run one case in a new process and check the message that it prints
SUBROUTINE CheckMessage(n, routine, values)
  CHARACTER(*), INTENT(IN) :: n, routine, values
  CHARACTER(:), ALLOCATABLE :: exe, outFile, text
  CHARACTER(512) :: aline, iomsg
  INTEGER :: length, istat, unitNo

  CALL GET_COMMAND_ARGUMENT(0, length=length)
  ALLOCATE (CHARACTER(length) :: exe)
  CALL GET_COMMAND_ARGUMENT(0, exe)
  outFile = exe//"_"//n//".out"
  istat = -1
  CALL EXECUTE_COMMAND_LINE('"'//exe//'" '//n//' > "'//outFile// &
                            '" 2>/dev/null', exitstat=istat)

  text = ""
  OPEN (newunit=unitNo, file=outFile, status="old", action="read")
  readLoop: DO
    READ (unitNo, "(A)", iostat=length, iomsg=iomsg) aline
    IF (length .NE. 0) EXIT readLoop
    text = text//TRIM(aline)//NEW_LINE("a")
  END DO readLoop
  CLOSE (unitNo, status="delete")

  IF (istat .EQ. 3) THEN
    CALL OK(.TRUE., routine//": release build, no message")
    RETURN
  END IF

  CALL OK(INDEX(text, "my caller") .GT. 0, routine//": caller")
  CALL OK(INDEX(text, routine) .GT. 0, routine//": routine name")
  CALL OK(INDEX(text, values) .GT. 0, routine//": values")
END SUBROUTINE CheckMessage

END PROGRAM main
