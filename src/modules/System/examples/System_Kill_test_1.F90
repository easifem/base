!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Kill with the null signal

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INT
USE SystemInterface, ONLY: System_Getpid
USE SystemInterface, ONLY: System_Kill
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_INT) :: ierr

! Test 1: signal 0 sends nothing; it checks that the process exists
ierr = System_Kill(System_Getpid(), 0_C_INT)
CALL OK(ierr .EQ. 0, "System_Kill: the process exists")

! Test 2: an invalid signal number
ierr = System_Kill(System_Getpid(), 10000_C_INT)
CALL OK(ierr .EQ. -1, "System_Kill: invalid signal")

! Test 3: no such process
ierr = System_Kill(HUGE(1_C_INT), 0_C_INT)
CALL OK(ierr .EQ. -1, "System_Kill: no such process")
END PROGRAM main
