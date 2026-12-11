!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: ReduceVoigtTangent_ with wrong arguments
!
! The arguments are an unknown Voigt form, and an `ans` that is too
! small. A debug build of the library stops with an error, a release
! build does not check them (easifem/base#372). `DEBUG_VER` comes from
! the library, so it tells which build the program links to.
!
! The error stops the program. So the program runs itself with the name
! of the case as the argument, and looks for the error in the output.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: VoigtForm3D
USE GlobalData, ONLY: VoigtFormPlaneStress
USE MaterialJacobian_Method, ONLY: IsotropicTangent
USE MaterialJacobian_Method, ONLY: ReduceVoigtTangent_
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
LOGICAL(LGT), PARAMETER :: isDebug = .TRUE.
#else
LOGICAL(LGT), PARAMETER :: isDebug = .FALSE.
#endif
REAL(DFP) :: C(6, 6), ans(6, 6)
INTEGER(I4B) :: nrow, ncol
CHARACTER(16) :: arg

IF (COMMAND_ARGUMENT_COUNT() .EQ. 0) THEN
  ! Test 1: unknown Voigt form
  CALL RunChild("form", "unknown voigtForm")

  ! Test 2: too few rows
  CALL RunChild("rows", "ans is too small")

  ! Test 3: too few columns
  CALL RunChild("cols", "ans is too small")

ELSE
  CALL GET_COMMAND_ARGUMENT(1, arg)
  C = IsotropicTangent(1.5_DFP, 0.5_DFP)

  ! the sections are parts of a 6x6 array, so that a release build
  ! writes inside the array
  SELECT CASE (TRIM(arg))
  CASE ("form")
    CALL ReduceVoigtTangent_(C, 99_I4B, ans, nrow, ncol)
  CASE ("rows")
    CALL ReduceVoigtTangent_(C, VoigtForm3D, ans(1:4, :), nrow, ncol)
  CASE ("cols")
    CALL ReduceVoigtTangent_(C, VoigtFormPlaneStress, ans(:, 1:2), nrow, &
                             ncol)
  CASE DEFAULT
    ERROR STOP "invalid case"
  END SELECT
  PRINT "(2I4)", nrow, ncol
END IF

CONTAINS

!> Runs this program for one case and checks the result
SUBROUTINE RunChild(name, errmsg)
  CHARACTER(*), INTENT(IN) :: name
  !! name of the case
  CHARACTER(*), INTENT(IN) :: errmsg
  !! part of the error message of a debug build
  CHARACTER(1024) :: exe, message
  INTEGER :: status, cmdstatus

  CALL GET_COMMAND_ARGUMENT(0, exe)

  ! grep returns 0 if it finds the error, else 1
  status = -1
  CALL EXECUTE_COMMAND_LINE( &
    '"'//TRIM(exe)//'" '//name//' 2>&1 | grep -q "'//errmsg//'"', &
    exitstat=status, cmdstat=cmdstatus, cmdmsg=message)

  CALL OK(cmdstatus .EQ. 0 .AND. status .EQ. MERGE(0, 1, isDebug), &
          name//": error in a debug build only")
END SUBROUTINE RunChild

END PROGRAM main
