!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: System_Signal reports a bad signum and a failed signal call
!
! Regression test for issue #886: a signum outside 1 to 64 wrote
! outside handler_ptr_array, and a failure of C signal was not visible.

MODULE System_Signal_Test2_Handler
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT
IMPLICIT NONE
PRIVATE
PUBLIC :: MyHandler
PUBLIC :: caught

INTEGER(C_INT), VOLATILE :: caught = 0

CONTAINS

SUBROUTINE MyHandler(signum)
  INTEGER(C_INT), INTENT(IN) :: signum
  caught = signum
END SUBROUTINE MyHandler

END MODULE System_Signal_Test2_Handler

PROGRAM main
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT
USE System_Signal_Test2_Handler, ONLY: MyHandler
USE System_Signal_Test2_Handler, ONLY: caught
USE SystemInterface, ONLY: System_Getpid
USE SystemInterface, ONLY: System_Kill
USE SystemSignal_Method, ONLY: System_Signal
USE SystemSignal_Method, ONLY: f_handler
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_INT), PARAMETER :: SIGKILL = 9, SIGTERM = 15
INTEGER :: ierr
INTEGER(C_INT) :: ret

! Test 1: a signum above 64 gives ierr = 1
CALL System_Signal(100, MyHandler, ierr)
CALL OK(ierr .EQ. 1, "System_Signal: signum above 64")

! Test 2: a signum of 0 gives ierr = 1
CALL System_Signal(0, MyHandler, ierr)
CALL OK(ierr .EQ. 1, "System_Signal: signum 0")

! Test 3: SIGKILL cannot be handled, so ierr = 2
CALL System_Signal(SIGKILL, MyHandler, ierr)
CALL OK(ierr .EQ. 2, "System_Signal: SIGKILL fails")

! Test 4: f_handler does nothing for SIGKILL after the failed call
caught = 0
CALL f_handler(SIGKILL)
CALL OK(caught .EQ. 0, "System_Signal: failed call keeps no handler")

! Test 5: f_handler ignores a signum out of range
CALL f_handler(100_C_INT)
CALL OK(caught .EQ. 0, "f_handler: signum out of range")

! Test 6: a valid call gives ierr = 0 and the handler runs
CALL System_Signal(INT(SIGTERM), MyHandler, ierr)
ret = System_Kill(System_Getpid(), SIGTERM)
CALL OK(ierr .EQ. 0 .AND. ret .EQ. 0 .AND. caught .EQ. SIGTERM, &
        "System_Signal: valid signum")
END PROGRAM main
