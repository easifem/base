!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: GetTangent with an unknown Voigt form
!
! A debug build of the library stops with an error, a release build
! returns the 6x6 tangent (easifem/base#372). `DEBUG_VER` comes from the
! library, so it tells which build the program links to.
!
! The error stops the program. So the program runs itself with the
! Voigt form as the argument, and looks for the error in the output.

PROGRAM main
USE BaseType, ONLY: MaterialJacobian_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MaterialJacobian_Method, ONLY: GetTangent
USE MaterialJacobian_Method, ONLY: Initiate
USE MaterialJacobian_Method, ONLY: IsotropicTangent
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
LOGICAL(LGT), PARAMETER :: isDebug = .TRUE.
#else
LOGICAL(LGT), PARAMETER :: isDebug = .FALSE.
#endif
TYPE(MaterialJacobian_) :: obj
CHARACTER(16) :: arg
INTEGER(I4B) :: voigtForm

IF (COMMAND_ARGUMENT_COUNT() .EQ. 0) THEN
  ! Test 1: a value that is not a VoigtForm* constant
  CALL RunChild("99")

ELSE
  CALL GET_COMMAND_ARGUMENT(1, arg)
  READ (arg, *) voigtForm
  CALL Initiate(obj, IsotropicTangent(1.5_DFP, 0.5_DFP))
  PRINT "(2I4)", SHAPE(GetTangent(obj, voigtForm))
END IF

CONTAINS

!> Runs this program for one Voigt form and checks the result
SUBROUTINE RunChild(form)
  CHARACTER(*), INTENT(IN) :: form
  !! Voigt form
  CHARACTER(1024) :: exe, message
  INTEGER :: status, cmdstatus

  CALL GET_COMMAND_ARGUMENT(0, exe)

  ! grep returns 0 if it finds the error, else 1
  status = -1
  CALL EXECUTE_COMMAND_LINE( &
    '"'//TRIM(exe)//'" '//form//' 2>&1 | grep -q "unknown voigtForm"', &
    exitstat=status, cmdstat=cmdstatus, cmdmsg=message)

  CALL OK(cmdstatus .EQ. 0 .AND. status .EQ. MERGE(0, 1, isDebug), &
          "voigtForm "//form//": error in a debug build only")
END SUBROUTINE RunChild

END PROGRAM main
