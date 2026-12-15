!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing that SymEigenValuesUpto3 stops for a wrong size
!
! A wrong size stops the program. So the test runs itself again, with the
! size of the matrix as argument, and checks the exit status.

PROGRAM main
USE EigenUtility, ONLY: SymEigenValuesUpto3
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(16) :: arg
INTEGER(I4B) :: n

IF (COMMAND_ARGUMENT_COUNT() .GT. 0) THEN
  CALL GET_COMMAND_ARGUMENT(1, arg)
  READ (arg, *) n
  CALL Compute(n)
ELSE
  ! Test 1: size 3 works
  CALL OK(ExitStatus("3") .EQ. 0, "size 3 does not stop")

  ! Test 2: size 4 is an error
  CALL OK(ExitStatus("4") .NE. 0, "size 4 stops")
END IF

CONTAINS

! Compute the eigenvalues of the zero matrix of size n
SUBROUTINE Compute(n)
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: mat(n, n), w(n)
  mat = 0.0_DFP
  w = SymEigenValuesUpto3(mat)
  PRINT *, w
END SUBROUTINE Compute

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
