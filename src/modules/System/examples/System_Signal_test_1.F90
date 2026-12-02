!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Signal

MODULE System_Signal_Test_Handler
USE ISO_C_BINDING, ONLY: C_INT
IMPLICIT NONE
PRIVATE
PUBLIC :: MyHandler
PUBLIC :: caught
PUBLIC :: total

INTEGER(C_INT), VOLATILE :: caught = 0
INTEGER(C_INT), VOLATILE :: total = 0

CONTAINS

SUBROUTINE MyHandler(signum)
  INTEGER(C_INT), INTENT(IN) :: signum
  caught = signum
  total = total + 1
END SUBROUTINE MyHandler

END MODULE System_Signal_Test_Handler

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INT
USE System_Signal_Test_Handler, ONLY: MyHandler
USE System_Signal_Test_Handler, ONLY: caught
USE System_Signal_Test_Handler, ONLY: total
USE SystemInterface, ONLY: System_Getpid
USE SystemInterface, ONLY: System_Kill
USE SystemSignal_Method, ONLY: System_Signal
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_INT), PARAMETER :: SIGINT = 2, SIGTERM = 15
INTEGER(C_INT) :: ierr

! Test 1: the handler runs when the signal arrives
CALL System_Signal(SIGTERM, MyHandler)
ierr = System_Kill(System_Getpid(), SIGTERM)
CALL OK(caught .EQ. SIGTERM .AND. total .EQ. 1, &
        "System_Signal: handler runs")

! Test 2: one handler can handle several signals
CALL System_Signal(SIGINT, MyHandler)
ierr = System_Kill(System_Getpid(), SIGINT)
CALL OK(caught .EQ. SIGINT .AND. total .EQ. 2, &
        "System_Signal: second signal")

! Test 3: without a handler, the signal does nothing
CALL System_Signal(SIGTERM)
ierr = System_Kill(System_Getpid(), SIGTERM)
CALL OK(ierr .EQ. 0 .AND. total .EQ. 2, "System_Signal: without a handler")
END PROGRAM main
