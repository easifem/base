!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Signal

MODULE C_Signal_Test_Handler
USE ISO_C_BINDING, ONLY: C_INT
IMPLICIT NONE
PRIVATE
PUBLIC :: MyHandler
PUBLIC :: caught

INTEGER(C_INT), VOLATILE :: caught = 0

CONTAINS

SUBROUTINE MyHandler(signum) BIND(C)
  INTEGER(C_INT), VALUE, INTENT(IN) :: signum
  caught = signum
END SUBROUTINE MyHandler

END MODULE C_Signal_Test_Handler

PROGRAM main
USE C_Signal_Test_Handler, ONLY: MyHandler
USE C_Signal_Test_Handler, ONLY: caught
USE ISO_C_BINDING, ONLY: C_ASSOCIATED
USE ISO_C_BINDING, ONLY: C_FUNLOC
USE ISO_C_BINDING, ONLY: C_FUNPTR
USE ISO_C_BINDING, ONLY: C_INT
USE SystemInterface, ONLY: C_Signal
USE SystemInterface, ONLY: System_Getpid
USE SystemInterface, ONLY: System_Kill
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_INT), PARAMETER :: SIGTERM = 15
TYPE(C_FUNPTR) :: oldHandler
INTEGER(C_INT) :: ierr

! Test 1: the installed handler runs when the signal arrives
oldHandler = C_Signal(SIGTERM, C_FUNLOC(MyHandler))
ierr = System_Kill(System_Getpid(), SIGTERM)
CALL OK(ierr .EQ. 0 .AND. caught .EQ. SIGTERM, "C_Signal: handler runs")

! Test 2: the result is the previous handler
oldHandler = C_Signal(SIGTERM, C_FUNLOC(MyHandler))
CALL OK(C_ASSOCIATED(oldHandler, C_FUNLOC(MyHandler)), &
        "C_Signal: previous handler")
END PROGRAM main
