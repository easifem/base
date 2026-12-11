!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: L2 projection with a singular mass matrix or small arrays
!
! One quadrature point and two space shape functions give a singular mass
! matrix. A debug build of the library then stops with an error. It also
! stops if ans, massMat or ipiv is too small. A release build does not
! check this, so there the tests are skipped.
!
! The error stops the program. So the program runs itself once for each
! case, with the routine and the case as arguments, and reads the output.
! Case 0, with a small func, tells if the library is a debug build.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Projection_Method, ONLY: GetL2ProjectionDOFValueFromQuadrature
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: returned = "the routine returned"
CHARACTER(*), PARAMETER :: msgs(4) = [CHARACTER(32) :: &
                                      "The mass matrix is singular", &
                                      "Size of ans=", &
                                      "Size of massMat=", &
                                      "Size of ipiv="]
CHARACTER(16) :: arg
CHARACTER(64) :: label
LOGICAL(LGT) :: isDebug
INTEGER(I4B) :: num, icase

IF (COMMAND_ARGUMENT_COUNT() .EQ. 0) THEN
  isDebug = IsStopped(1_I4B, 0_I4B, "Size of func=")
  DO icase = 1, SIZE(msgs)
    DO num = 1, 4
      WRITE (label, "(A, I0, A, I0)") "routine ", num, ", case ", icase
      IF (isDebug) THEN
        CALL OK(IsStopped(num, icase, TRIM(msgs(icase))), &
                TRIM(label)//": "//TRIM(msgs(icase)))
      ELSE
        CALL OK(.TRUE., TRIM(label)//": skipped, release build")
      END IF
    END DO
  END DO
ELSE
  CALL GET_COMMAND_ARGUMENT(1, arg)
  READ (arg, *) num
  CALL GET_COMMAND_ARGUMENT(2, arg)
  READ (arg, *) icase
  CALL CallRoutine(num, icase)
  PRINT "(A)", returned
END IF

CONTAINS

!> Runs this program for one case. True if it stops with the message.
FUNCTION IsStopped(num, icase, msg) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: num
  !! number of the routine
  INTEGER(I4B), INTENT(IN) :: icase
  !! number of the case
  CHARACTER(*), INTENT(IN) :: msg
  !! part of the error message
  LOGICAL(LGT) :: ans
  CHARACTER(1024) :: exe, line, message
  CHARACTER(32) :: args
  CHARACTER(64) :: stamp
  CHARACTER(:), ALLOCATABLE :: logfile
  INTEGER :: status, cmdstatus, iunit, ios, tick

  CALL GET_COMMAND_ARGUMENT(0, exe)
  CALL SYSTEM_CLOCK(tick)
  WRITE (args, "(I0, 1X, I0)") num, icase
  WRITE (stamp, "(I0, A, I0, A, I0)") tick, "-", num, "-", icase
  logfile = "/tmp/GetL2ProjectionDOFValueFromQuadrature_test_5-"// &
            TRIM(stamp)

  CALL EXECUTE_COMMAND_LINE( &
    '"'//TRIM(exe)//'" '//TRIM(args)//' > "'//logfile//'" 2>&1', &
    exitstat=status, cmdstat=cmdstatus, cmdmsg=message)

  ans = .FALSE.
  OPEN (NEWUNIT=iunit, file=logfile, status="old", action="read", &
        iostat=ios, iomsg=message)
  IF (ios .NE. 0) RETURN

  readLog: DO
    READ (iunit, "(A)", iostat=ios, iomsg=message) line
    IF (ios .NE. 0) EXIT readLog
    IF (INDEX(line, msg) .GT. 0) ans = .TRUE.
    IF (INDEX(line, returned) .GT. 0) THEN
      ans = .FALSE.
      EXIT readLog
    END IF
  END DO readLog
  CLOSE (iunit, status="delete")

  ans = ans .AND. cmdstatus .EQ. 0
END FUNCTION IsStopped

!> Calls one routine with the data of one case
SUBROUTINE CallRoutine(num, icase)
  INTEGER(I4B), INTENT(IN) :: num
  !! number of the routine
  INTEGER(I4B), INTENT(IN) :: icase
  !! number of the case
  TYPE(ElemShapeData_) :: elemsd, timeElemsd
  REAL(DFP) :: func(2, 1), ans(2), massMat(2, 2)
  INTEGER(I4B) :: ipiv(2), tsize, nf, na, nm, np

  ! sizes of func, ans, massMat and ipiv, 1 is too small
  nf = MERGE(1_I4B, 2_I4B, icase .EQ. 0)
  na = MERGE(1_I4B, 2_I4B, icase .EQ. 2)
  nm = MERGE(1_I4B, 2_I4B, icase .EQ. 3)
  np = MERGE(1_I4B, 2_I4B, icase .EQ. 4)

  elemsd%nns = 2
  IF (icase .EQ. 1) THEN
    ! one point at the centre, the mass matrix is singular
    elemsd%nips = 1
    elemsd%N = RESHAPE([0.5_DFP, 0.5_DFP], [2, 1])
    elemsd%ws = [2.0_DFP]
    elemsd%js = [1.0_DFP]
    elemsd%thickness = [1.0_DFP]
  ELSE
    ! points at the nodes, the mass matrix is the identity
    elemsd%nips = 2
    elemsd%N = RESHAPE([1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], [2, 2])
    elemsd%ws = [1.0_DFP, 1.0_DFP]
    elemsd%js = [1.0_DFP, 1.0_DFP]
    elemsd%thickness = [1.0_DFP, 1.0_DFP]
  END IF

  timeElemsd%nns = 1
  timeElemsd%nips = 1
  timeElemsd%N = RESHAPE([1.0_DFP], [1, 1])
  timeElemsd%ws = [1.0_DFP]
  timeElemsd%js = [1.0_DFP]
  timeElemsd%thickness = [1.0_DFP]

  func = 1.0_DFP

  SELECT CASE (num)
  CASE (1)
    CALL GetL2ProjectionDOFValueFromQuadrature( &
      elemsd=elemsd, func=func(1:nf, 1), ans=ans(1:na), tsize=tsize, &
      massMat=massMat(1:nm, 1:nm), ipiv=ipiv(1:np), &
      skipVertices=math%no, tVertices=2_I4B)
  CASE (2)
    CALL GetL2ProjectionDOFValueFromQuadrature( &
      elemsd=elemsd, timeElemsd=timeElemsd, func=func, ans=ans(1:na), &
      tsize=tsize, massMat=massMat(1:nm, 1:nm), ipiv=ipiv(1:np), &
      skipVertices=math%no, tSpaceVertices=2_I4B, tTimeVertices=1_I4B)
  CASE (3)
    CALL GetL2ProjectionDOFValueFromQuadrature( &
      elemsd=elemsd, ans=ans(1:na), tsize=tsize, &
      massMat=massMat(1:nm, 1:nm), ipiv=ipiv(1:np), &
      skipVertices=math%no, tVertices=2_I4B)
  CASE (4)
    CALL GetL2ProjectionDOFValueFromQuadrature( &
      elemsd=elemsd, timeElemsd=timeElemsd, ans=ans(1:na), tsize=tsize, &
      massMat=massMat(1:nm, 1:nm), ipiv=ipiv(1:np), &
      skipVertices=math%no, tSpaceVertices=2_I4B, tTimeVertices=1_I4B)
  CASE DEFAULT
    ERROR STOP "invalid routine number"
  END SELECT
END SUBROUTINE CallRoutine

END PROGRAM main
