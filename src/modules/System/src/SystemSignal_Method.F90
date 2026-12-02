! This module is mainly taken from the source:
! https://github.com/urbanjost/M_system.
! The original name of the program has been changed
! from M_SYSTEM to System_Method.
! This is to confirm to the coding sytles of easifem.
! Original program has been re-organized into module and submodule.
! If you are using easifem for getting methods defined in this
! module, then please use M_System module by using the above link.
! We would like to thank the original author Urban Jost for creating
! This useful module.

!> author: John S. Urban
! date: 2026-02-04
! summary: Installs Fortran subroutines as handlers of system signals
!
! This module lets a Fortran subroutine run when the program receives a
! signal, such as `SIGINT` or `SIGUSR1`. The module has these parts:
!
! 1. [[SystemSignal_Method:handler]] is the form of a handler.
! 2. [[SystemSignal_Method:System_Signal]] installs a handler.
! 3. [[SystemSignal_Method:f_handler]] receives the signal from C and
!    calls the installed handler.
!
! The module is based on the project `M_system` by Urban Jost, at
! https://github.com/urbanjost/M_system.
!
! A system call talks to the operating system directly. It is slower than
! a normal function call.
!
! @note
! Always check the return value of a system call.
! @endnote
!
! See also: [[SystemInterface]]

MODULE SystemSignal_Method
USE ISO_C_BINDING, ONLY: C_FUNPTR
USE ISO_C_BINDING, ONLY: C_INT
IMPLICIT NONE

PRIVATE
PUBLIC :: System_Signal
PUBLIC :: handler
PUBLIC :: handler_ptr_array
PUBLIC :: f_handler

!----------------------------------------------------------------------------
!                                                                    handler
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Form of a signal handler
!
! This abstract interface describes a signal handler. A handler is a
! subroutine with one argument, the number of the signal it received.
! Write your handler in this form and pass it to [[System_Signal]].
!
! One handler can serve several signals. It tells them apart with
! `signum`.
!
! Examples
!
! - [test 1](|base|System/examples/System_Signal_test_1.F90)
!
! See also: [[System_Signal]], [[f_handler]]

ABSTRACT INTERFACE
  SUBROUTINE handler(signum)
    IMPORT :: C_INT
    INTEGER(C_INT), INTENT(IN) :: signum
    !! number of the signal that the program received
  END SUBROUTINE handler
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Holds a pointer to a signal handler
!
! This type wraps a pointer to a [[SystemSignal_Method:handler]]
! subroutine. Fortran cannot make an array of procedure pointers, so the
! module uses an array of this type instead.
! The component `sub` points to the handler subroutine.

TYPE handler_pointer
  PROCEDURE(handler), POINTER, NOPASS :: sub
  !! pointer to the handler subroutine
END TYPE handler_pointer

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTEGER, PARAMETER :: NO_OF_SIGNALS = 64
!! number of signals, obtained with the command `kill -l`
TYPE(handler_pointer) :: handler_ptr_array(NO_OF_SIGNALS)
!! installed handler of each signal, indexed by signal number

!----------------------------------------------------------------------------
!                                                          f_handler@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Entry point that C calls when a signal arrives
!
! Calls the handler that [[System_Signal]] stored for the signal
! `signum`. If no handler is stored, it does nothing.
!
! The system calls this routine, not the user. [[System_Signal]] passes
! it to the C function `signal` for every signal.
!
! @note
! `signum` must be in the range 1 to 64.
! @endnote
!
! Examples
!
! - [test 1](|base|System/examples/f_handler_test_1.F90)
!
! See also: [[System_Signal]], [[handler]]

INTERFACE
  MODULE SUBROUTINE f_handler(signum) BIND(c)
    INTEGER(C_INT), INTENT(IN), VALUE :: signum
    !! number of the signal that the program received
  END SUBROUTINE f_handler
END INTERFACE

!----------------------------------------------------------------------------
!                                                      System_Signal@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Installs a handler for a signal
!
! Makes the subroutine `handler_routine` run when the program receives
! the signal `signum`. The handler has the form of [[handler]].
!
! The same subroutine can serve several signals. Call `System_Signal`
! once for each signal.
!
! If `handler_routine` is missing, the call installs a handler that does
! nothing. This does not ignore the signal. The signal can still
! interrupt a sleep or an idle wait.
!
! @note
! The signals `SIGKILL` and `SIGSTOP` cannot be handled.
! @endnote
!
! @note
! `signum` must be in the range 1 to 64.
! @endnote
!
! Examples
!
! - [test 1](|base|System/examples/System_Signal_test_1.F90)
!
! See also: [[handler]], [[f_handler]], [[SystemInterface:C_Signal]]

INTERFACE
  MODULE SUBROUTINE System_Signal(signum, handler_routine)
    INTEGER, INTENT(IN) :: signum
    !! signal number, from 1 to 64
    PROCEDURE(handler), OPTIONAL :: handler_routine
    !! subroutine to run on the signal; default is a do-nothing handler
    TYPE(C_FUNPTR) :: ret, c_handler
  END SUBROUTINE System_Signal
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE SystemSignal_Method
