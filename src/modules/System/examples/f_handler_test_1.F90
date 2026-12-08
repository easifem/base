!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing f_handler

MODULE f_handler_Test_Handler
USE ISO_C_BINDING, ONLY: C_INT
IMPLICIT NONE
PRIVATE
PUBLIC :: MyHandler
PUBLIC :: caught

INTEGER(C_INT) :: caught = 0

CONTAINS

SUBROUTINE MyHandler(signum)
  INTEGER(C_INT), INTENT(IN) :: signum
  caught = signum
END SUBROUTINE MyHandler

END MODULE f_handler_Test_Handler

PROGRAM main
USE f_handler_Test_Handler, ONLY: MyHandler
USE f_handler_Test_Handler, ONLY: caught
USE ISO_C_BINDING, ONLY: C_INT
USE SystemSignal_Method, ONLY: System_Signal
USE SystemSignal_Method, ONLY: f_handler
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: calls the handler installed for the signal
CALL System_Signal(15, MyHandler)
CALL f_handler(15_C_INT)
CALL OK(caught .EQ. 15, "f_handler: calls the handler")

! Test 2: does nothing if the signal has no handler
caught = 0
CALL System_Signal(15)
CALL f_handler(15_C_INT)
CALL OK(caught .EQ. 0, "f_handler: no handler")
END PROGRAM main
