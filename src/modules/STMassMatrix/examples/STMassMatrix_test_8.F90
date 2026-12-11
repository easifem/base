!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: STMassMatrix with invalid values of term1, term2 and opt
!
! `term1` and `term2` must be `DEL_NONE` or `DEL_t`. With a vector
! coefficient, `opt` must be 1, 2, 3 or 4. If the library is a debug
! build, a wrong value stops the program with an error. Otherwise the
! result is a zero-size array.
!
! The error stops the program. So the program runs itself once for each
! routine and wrong argument, and checks the exit status and the output.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: DEL_NONE
USE BaseType, ONLY: DEL_t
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

CHARACTER(*), PARAMETER :: okmsg = "result has zero size"
CHARACTER(16) :: arg1, arg2
INTEGER(I4B) :: ii

IF (COMMAND_ARGUMENT_COUNT() .EQ. 0) THEN
  ! Test 1: wrong term1 and term2 in mat4_STMassMatrix_1 to _7
  DO ii = 1, 7
    CALL RunChild(ii, "term1")
    CALL RunChild(ii, "term2")
  END DO

  ! Test 2: wrong opt in the routines with a vector coefficient
  CALL RunChild(3, "opt")
  CALL RunChild(6, "opt")
ELSE
  CALL GET_COMMAND_ARGUMENT(1, arg1)
  CALL GET_COMMAND_ARGUMENT(2, arg2)
  READ (arg1, *) ii
  CALL CallRoutine(ii, TRIM(arg2))
END IF

CONTAINS

!> Runs this program for one routine and one wrong argument
SUBROUTINE RunChild(num, bad)
  INTEGER(I4B), INTENT(IN) :: num
  !! number of the routine
  CHARACTER(*), INTENT(IN) :: bad
  !! name of the wrong argument
  CHARACTER(1024) :: exe, line, message
  CHARACTER(16) :: numstr, stamp
  CHARACTER(:), ALLOCATABLE :: logfile
  INTEGER :: status, cmdstatus, iunit, ios, tick
  LOGICAL(LGT) :: hasError, hasOk, isok

  CALL GET_COMMAND_ARGUMENT(0, exe)
  CALL SYSTEM_CLOCK(tick)
  WRITE (numstr, "(I0)") num
  WRITE (stamp, "(I0)") tick
  logfile = "/tmp/STMassMatrix_test_8-"//TRIM(stamp)//"-"// &
            TRIM(numstr)//bad

  status = 0
  CALL EXECUTE_COMMAND_LINE( &
    '"'//TRIM(exe)//'" '//TRIM(numstr)//' '//bad//' > "'//logfile// &
    '" 2>&1', exitstat=status, cmdstat=cmdstatus, cmdmsg=message)

  hasError = .FALSE.
  hasOk = .FALSE.
  OPEN (NEWUNIT=iunit, file=logfile, status="old", action="read", &
        iostat=ios, iomsg=message)
  IF (ios .EQ. 0) THEN
    readLog: DO
      READ (iunit, "(A)", iostat=ios, iomsg=message) line
      IF (ios .NE. 0) EXIT readLog
      IF (INDEX(line, bad//" must be") .GT. 0) hasError = .TRUE.
      IF (INDEX(line, okmsg) .GT. 0) hasOk = .TRUE.
    END DO readLog
    CLOSE (iunit, status="delete")
  END IF

  ! debug library: error; release library: zero-size result
  isok = (status .NE. 0 .AND. hasError) .OR. (status .EQ. 0 .AND. hasOk)
  CALL OK(cmdstatus .EQ. 0 .AND. isok, &
          "mat4_STMassMatrix_"//TRIM(numstr)//": wrong "//bad)
END SUBROUTINE RunChild

!> Calls one routine with one wrong argument
SUBROUTINE CallRoutine(num, bad)
  INTEGER(I4B), INTENT(IN) :: num
  !! number of the routine
  CHARACTER(*), INTENT(IN) :: bad
  !! name of the wrong argument
  TYPE(STElemShapeData_) :: st(1)
  TYPE(FEVariable_) :: s, v, m
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  INTEGER(I4B) :: term1, term2, opt
  LOGICAL(LGT) :: isok

  s = NodalVariable(2.0_DFP, Scalar, Constant)
  v = NodalVariable([1.0_DFP, 2.0_DFP], Vector, Constant)
  m = NodalVariable(RESHAPE([1.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP], &
                            [2, 2]), Matrix, Constant)

  term1 = DEL_t
  term2 = DEL_NONE
  opt = 1
  SELECT CASE (bad)
  CASE ("term1")
    term1 = DEL_X
  CASE ("term2")
    term2 = DEL_X
  CASE ("opt")
    opt = 5
  CASE DEFAULT
    ERROR STOP "invalid argument name"
  END SELECT

  ! No kernel runs, so the shape data st stays empty
  SELECT CASE (num)
  CASE (1)
    ans = STMassMatrix(test=st, trial=st, term1=term1, term2=term2)
  CASE (2)
    ans = STMassMatrix(test=st, trial=st, term1=term1, term2=term2, &
                       rho=s, rhorank=Scalar)
  CASE (3)
    ans = STMassMatrix(test=st, trial=st, term1=term1, term2=term2, &
                       rho=v, rhorank=Vector, opt=opt)
  CASE (4)
    ans = STMassMatrix(test=st, trial=st, term1=term1, term2=term2, &
                       rho=m, rhorank=Matrix)
  CASE (5)
    ans = STMassMatrix(test=st, trial=st, term1=term1, term2=term2, &
                       c1=s, c1rank=Scalar, c2=s, c2rank=Scalar)
  CASE (6)
    ans = STMassMatrix(test=st, trial=st, term1=term1, term2=term2, &
                       c1=s, c1rank=Scalar, c2=v, c2rank=Vector, opt=opt)
  CASE (7)
    ans = STMassMatrix(test=st, trial=st, term1=term1, term2=term2, &
                       c1=s, c1rank=Scalar, c2=m, c2rank=Matrix)
  CASE DEFAULT
    ERROR STOP "invalid routine number"
  END SELECT

  isok = ALLOCATED(ans)
  IF (isok) isok = ALL(SHAPE(ans) .EQ. 0)
  IF (isok) PRINT "(A)", okmsg
END SUBROUTINE CallRoutine

END PROGRAM main
