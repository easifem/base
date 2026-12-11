!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: STMassMatrix with test and trial on different quadrature points
!
! `test` and `trial` must use the same time and space quadrature points.
! A debug build of the library stops with an error if the number of
! points differs. A release build does not check it, so there the tests
! are skipped.
!
! The error stops the program. So the program runs itself once for each
! case and checks the exit status and the output. The case "term1", with
! an invalid `term1`, tells if the library is a debug build.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: DEL_NONE
USE BaseType, ONLY: DEL_X
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: STElemShapeData_
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE FEVariable_Method, ONLY: ASSIGNMENT(=)
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE STMassMatrix_Method, ONLY: STMassMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(16) :: arg1, arg2
LOGICAL(LGT) :: isDebug
INTEGER(I4B) :: ii

IF (COMMAND_ARGUMENT_COUNT() .EQ. 0) THEN
  isDebug = IsStopped(1, "term1", "term1 must be")
  IF (isDebug) THEN
    DO ii = 1, 7
      WRITE (arg1, "(I0)") ii
      ! Test 1: test has one time point, trial has two
      CALL OK(IsStopped(ii, "time", "same number of time points"), &
              "mat4_STMassMatrix_"//TRIM(arg1)//": time points differ")
      ! Test 2: test has one space point, trial has two
      CALL OK(IsStopped(ii, "space", "same number of space points"), &
              "mat4_STMassMatrix_"//TRIM(arg1)//": space points differ")
    END DO
  ELSE
    CALL OK(.TRUE., "STMassMatrix: skipped, release build")
  END IF
ELSE
  CALL GET_COMMAND_ARGUMENT(1, arg1)
  CALL GET_COMMAND_ARGUMENT(2, arg2)
  READ (arg1, *) ii
  CALL CallRoutine(ii, TRIM(arg2))
END IF

CONTAINS

!> Runs this program for one case. True if it stops with the message.
FUNCTION IsStopped(num, bad, msg) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: num
  !! number of the routine
  CHARACTER(*), INTENT(IN) :: bad
  !! what is wrong, "time", "space" or "term1"
  CHARACTER(*), INTENT(IN) :: msg
  !! part of the error message
  LOGICAL(LGT) :: ans
  CHARACTER(1024) :: exe, line, message
  CHARACTER(16) :: numstr, stamp
  CHARACTER(:), ALLOCATABLE :: logfile
  INTEGER :: status, cmdstatus, iunit, ios, tick

  CALL GET_COMMAND_ARGUMENT(0, exe)
  CALL SYSTEM_CLOCK(tick)
  WRITE (numstr, "(I0)") num
  WRITE (stamp, "(I0)") tick
  logfile = "/tmp/STMassMatrix_test_9-"//TRIM(stamp)//"-"// &
            TRIM(numstr)//bad

  status = 0
  CALL EXECUTE_COMMAND_LINE( &
    '"'//TRIM(exe)//'" '//TRIM(numstr)//' '//bad//' > "'//logfile// &
    '" 2>&1', exitstat=status, cmdstat=cmdstatus, cmdmsg=message)

  ans = .FALSE.
  OPEN (NEWUNIT=iunit, file=logfile, status="old", action="read", &
        iostat=ios, iomsg=message)
  IF (ios .EQ. 0) THEN
    readLog: DO
      READ (iunit, "(A)", iostat=ios, iomsg=message) line
      IF (ios .NE. 0) EXIT readLog
      ans = ans .OR. INDEX(line, msg) .GT. 0
    END DO readLog
    CLOSE (iunit, status="delete")
  END IF
  ans = ans .AND. cmdstatus .EQ. 0 .AND. status .NE. 0
END FUNCTION IsStopped

!> Calls one routine with one wrong input
SUBROUTINE CallRoutine(num, bad)
  INTEGER(I4B), INTENT(IN) :: num
  !! number of the routine
  CHARACTER(*), INTENT(IN) :: bad
  !! what is wrong, "time", "space" or "term1"
  TYPE(STElemShapeData_), ALLOCATABLE :: st1(:), st2(:)
  TYPE(FEVariable_) :: s, v, m
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  INTEGER(I4B) :: term1, term2

  s = NodalVariable(2.0_DFP, Scalar, Constant)
  v = NodalVariable([1.0_DFP, 2.0_DFP], Vector, Constant)
  m = NodalVariable(RESHAPE([1.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP], &
                            [2, 2]), Matrix, Constant)

  term1 = DEL_NONE
  term2 = DEL_NONE
  SELECT CASE (bad)
  CASE ("time")
    CALL MakeST(st1, nnt=1, nips=1)
    CALL MakeST(st2, nnt=2, nips=1)
  CASE ("space")
    CALL MakeST(st1, nnt=1, nips=1)
    CALL MakeST(st2, nnt=1, nips=2)
  CASE ("term1")
    CALL MakeST(st1, nnt=1, nips=1)
    CALL MakeST(st2, nnt=1, nips=1)
    term1 = DEL_X
  CASE DEFAULT
    ERROR STOP "invalid case name"
  END SELECT

  SELECT CASE (num)
  CASE (1)
    ans = STMassMatrix(test=st1, trial=st2, term1=term1, term2=term2)
  CASE (2)
    ans = STMassMatrix(test=st1, trial=st2, term1=term1, term2=term2, &
                       rho=s, rhorank=Scalar)
  CASE (3)
    ans = STMassMatrix(test=st1, trial=st2, term1=term1, term2=term2, &
                       rho=v, rhorank=Vector, opt=1)
  CASE (4)
    ans = STMassMatrix(test=st1, trial=st2, term1=term1, term2=term2, &
                       rho=m, rhorank=Matrix)
  CASE (5)
    ans = STMassMatrix(test=st1, trial=st2, term1=term1, term2=term2, &
                       c1=s, c1rank=Scalar, c2=s, c2rank=Scalar)
  CASE (6)
    ans = STMassMatrix(test=st1, trial=st2, term1=term1, term2=term2, &
                       c1=s, c1rank=Scalar, c2=v, c2rank=Vector, opt=1)
  CASE (7)
    ans = STMassMatrix(test=st1, trial=st2, term1=term1, term2=term2, &
                       c1=s, c1rank=Scalar, c2=m, c2rank=Matrix)
  CASE DEFAULT
    ERROR STOP "invalid routine number"
  END SELECT
END SUBROUTINE CallRoutine

!> Space-time shape data with one space and one time basis function
SUBROUTINE MakeST(obj, nnt, nips)
  TYPE(STElemShapeData_), ALLOCATABLE, INTENT(OUT) :: obj(:)
  !! space-time shape data
  INTEGER(I4B), INTENT(IN) :: nnt
  !! number of time quadrature points
  INTEGER(I4B), INTENT(IN) :: nips
  !! number of space quadrature points
  INTEGER(I4B) :: ipt

  ALLOCATE (obj(nnt))
  DO ipt = 1, nnt
    obj(ipt)%nsd = 1
    obj(ipt)%xidim = 1
    obj(ipt)%nns = 1
    obj(ipt)%nnt = 1
    obj(ipt)%nips = nips
    ALLOCATE (obj(ipt)%N(1, nips), source=1.0_DFP)
    ALLOCATE (obj(ipt)%ws(nips), source=1.0_DFP)
    ALLOCATE (obj(ipt)%js(nips), source=1.0_DFP)
    ALLOCATE (obj(ipt)%thickness(nips), source=1.0_DFP)
    ALLOCATE (obj(ipt)%T(1), source=1.0_DFP)
    obj(ipt)%wt = 1.0_DFP
    obj(ipt)%jt = 1.0_DFP
  END DO
END SUBROUTINE MakeST

END PROGRAM main
