! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>

SUBMODULE(SystemSignal_Method) Methods
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_FUNLOC
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INTPTR_T
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: ERROR_UNIT
USE SystemInterface, ONLY: C_Signal
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE f_handler
LOGICAL :: isok

isok = signum .GE. 1 .AND. signum .LE. NO_OF_SIGNALS
IF (.NOT. isok) RETURN

isok = ASSOCIATED(handler_ptr_array(signum)%sub)
IF (isok) THEN
  CALL handler_ptr_array(signum)%sub(signum)
END IF
END PROCEDURE f_handler

!----------------------------------------------------------------------------
!                                                               System_Signal
!----------------------------------------------------------------------------

MODULE PROCEDURE System_Signal
TYPE(C_FUNPTR) :: ret, c_handler
TYPE(handler_pointer) :: old
INTEGER :: ierr0
LOGICAL :: isok

ierr0 = 0

isok = signum .GE. 1 .AND. signum .LE. NO_OF_SIGNALS
IF (.NOT. isok) THEN
  ierr0 = 1
ELSE
  old%sub => handler_ptr_array(signum)%sub

  IF (PRESENT(handler_routine)) THEN
    handler_ptr_array(signum)%sub => handler_routine
  ELSE
    handler_ptr_array(signum)%sub => NULL()
  END IF

  c_handler = C_FUNLOC(f_handler)
  ret = C_Signal(INT(signum, C_INT), c_handler)

  ! C signal returns SIG_ERR, that is (sighandler_t) -1, on failure
  isok = TRANSFER(ret, 0_C_INTPTR_T) .NE. -1_C_INTPTR_T
  IF (.NOT. isok) THEN
    ierr0 = 2
    handler_ptr_array(signum)%sub => old%sub
  END IF
END IF

IF (PRESENT(ierr)) THEN
  ierr = ierr0
  RETURN
END IF

SELECT CASE (ierr0)
CASE (1)
  WRITE (ERROR_UNIT, '(A, I0, A, I0)') &
    "System_Signal: signum must be in 1 to ", NO_OF_SIGNALS, &
    ", but it is ", signum
CASE (2)
  WRITE (ERROR_UNIT, '(A, I0)') &
    "System_Signal: C signal failed for signum ", signum
CASE DEFAULT
  ! success: nothing to report
END SELECT
END PROCEDURE System_Signal

END SUBMODULE Methods
