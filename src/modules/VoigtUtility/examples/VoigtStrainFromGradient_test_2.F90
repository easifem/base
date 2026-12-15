!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: VoigtStrainFromGradient does not treat an invalid nsd as 3D
!
! An invalid nsd stops the program in a debug build. So the test runs
! itself again, with nsd as argument, and checks the exit status. The exit
! status is:
!
! - 1 if VoigtStrainFromGradient stops the program (debug build)
! - 0 if the strain is zero (release build)
! - 3 if the strain is not zero

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VoigtUtility, ONLY: VoigtStrainFromGradient
IMPLICIT NONE

CHARACTER(16) :: arg
INTEGER(I4B) :: nsd

IF (COMMAND_ARGUMENT_COUNT() .GT. 0) THEN
  CALL GET_COMMAND_ARGUMENT(1, arg)
  READ (arg, *) nsd
  CALL RunCase(nsd)
ELSE
  ! Test 1: nsd is zero
  CALL OK(IsValid("0"), "nsd = 0")
  ! Test 2: nsd is negative
  CALL OK(IsValid("-1"), "nsd = -1")
  ! Test 3: nsd is more than 3
  CALL OK(IsValid("4"), "nsd = 4")
END IF

CONTAINS

! Run one case
SUBROUTINE RunCase(nsd)
  INTEGER(I4B), INTENT(IN) :: nsd
  REAL(DFP) :: grad(3, 3), eps(6)

  grad = 1.0_DFP
  CALL VoigtStrainFromGradient(grad=grad, nsd=nsd, ans=eps)
  IF (ANY(ABS(eps) .GT. 0.0_DFP)) ERROR STOP 3
END SUBROUTINE RunCase

! Run one case in a new process and check its exit status
FUNCTION IsValid(n) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: n
  LOGICAL :: ans
  CHARACTER(:), ALLOCATABLE :: exe
  INTEGER :: length, istat
  CALL GET_COMMAND_ARGUMENT(0, length=length)
  ALLOCATE (CHARACTER(length) :: exe)
  CALL GET_COMMAND_ARGUMENT(0, exe)
  istat = -1
  CALL EXECUTE_COMMAND_LINE('"'//exe//'" '//n//' > /dev/null 2>&1', &
                            exitstat=istat)
  ans = istat .EQ. 0 .OR. istat .EQ. 1
END FUNCTION IsValid

END PROGRAM main
