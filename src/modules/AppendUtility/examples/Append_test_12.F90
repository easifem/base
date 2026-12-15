!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Append stops when the size of mask is wrong
!
! A wrong size stops the program. So the test runs itself again, with the
! number of a case as argument, and checks the exit status.

PROGRAM main
USE AppendUtility, ONLY: Append
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

LOGICAL(LGT), PARAMETER :: yes = .TRUE.
CHARACTER(16) :: arg
INTEGER(I4B) :: n

IF (COMMAND_ARGUMENT_COUNT() .GT. 0) THEN
  CALL GET_COMMAND_ARGUMENT(1, arg)
  READ (arg, *) n
  CALL RunCase(n)
ELSE
  ! Test 1: correct size of mask
  CALL OK(ExitStatus("1") .EQ. 0, "correct mask does not stop")

  ! Test 2: mask is not used when the appended vector is empty
  CALL OK(ExitStatus("2") .EQ. 0, "empty entry does not stop")

  ! Test 3: wrong size of mask
  CALL OK(ExitStatus("3") .NE. 0, "int, long mask stops")
  CALL OK(ExitStatus("4") .NE. 0, "real, short mask stops")
  CALL OK(ExitStatus("5") .NE. 0, "int, two vectors, long mask stops")
  CALL OK(ExitStatus("6") .NE. 0, "real, two vectors, short mask stops")
END IF

CONTAINS

! Run one case
SUBROUTINE RunCase(n)
  INTEGER(I4B), INTENT(IN) :: n
  INTEGER(I4B), ALLOCATABLE :: a(:)
  REAL(DFP), ALLOCATABLE :: b(:)
  INTEGER(I4B) :: noInt(0)

  SELECT CASE (n)
  CASE (1)
    CALL Append(a, [1, 2], mask=[yes, yes])
    CALL Append(b, [1.0_DFP], [2.0_DFP], mask=[yes])
  CASE (2)
    CALL Append(a, noInt, mask=[yes, yes])
    CALL Append(a, [1, 2], noInt, mask=[yes, yes])
  CASE (3)
    CALL Append(a, [1, 2], mask=[yes, yes, yes])
  CASE (4)
    CALL Append(b, [1.0_DFP, 2.0_DFP], mask=[yes])
  CASE (5)
    CALL Append(a, [1, 2], [3, 4], mask=[yes, yes, yes])
  CASE (6)
    CALL Append(b, [1.0_DFP, 2.0_DFP], [3.0_DFP, 4.0_DFP], mask=[yes])
  CASE DEFAULT
    PRINT *, "invalid case"
  END SELECT

  IF (ALLOCATED(a)) PRINT *, a
  IF (ALLOCATED(b)) PRINT *, b
END SUBROUTINE RunCase

! Run this program again with one argument
FUNCTION ExitStatus(n) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: n
  INTEGER :: ans
  CHARACTER(:), ALLOCATABLE :: exe
  INTEGER :: length
  CALL GET_COMMAND_ARGUMENT(0, length=length)
  ALLOCATE (CHARACTER(length) :: exe)
  CALL GET_COMMAND_ARGUMENT(0, exe)
  CALL EXECUTE_COMMAND_LINE('"'//exe//'" '//n//' > /dev/null 2>&1', &
                            exitstat=ans)
END FUNCTION ExitStatus

END PROGRAM main
