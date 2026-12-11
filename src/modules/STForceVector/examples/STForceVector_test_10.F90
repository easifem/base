!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: STForceVector_ with an unsupported value of term1
!
! `DEL_X_ALL` is not a valid `term1`. If the library is a debug build,
! the routine stops with an error. Otherwise it sets the sizes and gives
! a zero force vector.
!
! The error stops the program. So the program runs itself once for each
! routine, with the number of the routine as the argument, and checks the
! exit status and the output.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: DEL_X_ALL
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
USE STForceVector_Method, ONLY: STForceVector_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: errmsg = "term1 is not supported"
CHARACTER(*), PARAMETER :: okmsg = "outputs are defined"
CHARACTER(16) :: arg
INTEGER(I4B) :: ii

IF (COMMAND_ARGUMENT_COUNT() .EQ. 0) THEN
  ! Tests 8 to 14: obj_STForceVector_8 to obj_STForceVector_14
  DO ii = 8, 14
    CALL RunChild(ii)
  END DO
ELSE
  CALL GET_COMMAND_ARGUMENT(1, arg)
  READ (arg, *) ii
  CALL CallRoutine(ii)
END IF

CONTAINS

!> Runs this program for one routine and checks the result
SUBROUTINE RunChild(num)
  INTEGER(I4B), INTENT(IN) :: num
  !! number of the routine
  CHARACTER(1024) :: exe, line, message
  CHARACTER(16) :: numstr, stamp
  CHARACTER(:), ALLOCATABLE :: logfile
  INTEGER :: status, cmdstatus, iunit, ios, tick
  LOGICAL(LGT) :: hasError, hasOk, isok

  CALL GET_COMMAND_ARGUMENT(0, exe)
  CALL SYSTEM_CLOCK(tick)
  WRITE (numstr, "(I0)") num
  WRITE (stamp, "(I0)") tick
  logfile = "/tmp/STForceVector_test_10-"//TRIM(stamp)//"-"//TRIM(numstr)

  status = 0
  CALL EXECUTE_COMMAND_LINE( &
    '"'//TRIM(exe)//'" '//TRIM(numstr)//' > "'//logfile//'" 2>&1', &
    exitstat=status, cmdstat=cmdstatus, cmdmsg=message)

  hasError = .FALSE.
  hasOk = .FALSE.
  OPEN (NEWUNIT=iunit, file=logfile, status="old", action="read", &
        iostat=ios, iomsg=message)
  IF (ios .EQ. 0) THEN
    readLog: DO
      READ (iunit, "(A)", iostat=ios, iomsg=message) line
      IF (ios .NE. 0) EXIT readLog
      IF (INDEX(line, errmsg) .GT. 0) hasError = .TRUE.
      IF (INDEX(line, okmsg) .GT. 0) hasOk = .TRUE.
    END DO readLog
    CLOSE (iunit, status="delete")
  END IF

  ! debug library: error; release library: sizes are set, ans is zero
  isok = (status .NE. 0 .AND. hasError) .OR. (status .EQ. 0 .AND. hasOk)
  CALL OK(cmdstatus .EQ. 0 .AND. isok, &
          "obj_STForceVector_"//TRIM(numstr)//": term1=DEL_X_ALL")
END SUBROUTINE RunChild

!> Calls one routine with term1 = DEL_X_ALL
SUBROUTINE CallRoutine(num)
  INTEGER(I4B), INTENT(IN) :: num
  !! number of the routine
  TYPE(STElemShapeData_) :: st(1)
  TYPE(FEVariable_) :: s, v, m
  REAL(DFP) :: ans2(2, 3), ans3(2, 2, 3), ans4(2, 2, 2, 3)
  INTEGER(I4B) :: d1, d2, d3, d4
  LOGICAL(LGT) :: isok

  st(1)%nsd = 1
  st(1)%xidim = 1
  st(1)%nns = 2
  st(1)%nnt = 3
  st(1)%nips = 1

  s = NodalVariable(2.0_DFP, Scalar, Constant)
  v = NodalVariable([1.0_DFP, 2.0_DFP], Vector, Constant)
  m = NodalVariable(RESHAPE([1.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP], &
                            [2, 2]), Matrix, Constant)
  d1 = -1
  d2 = -1
  d3 = -1
  d4 = -1
  ans2 = 7.0_DFP
  ans3 = 7.0_DFP
  ans4 = 7.0_DFP
  isok = .FALSE.

  SELECT CASE (num)
  CASE (8)
    CALL STForceVector_(test=st, term1=DEL_X_ALL, ans=ans2, nrow=d1, &
                        ncol=d2)
  CASE (9)
    CALL STForceVector_(test=st, term1=DEL_X_ALL, c=s, crank=Scalar, &
                        ans=ans2, nrow=d1, ncol=d2)
  CASE (10)
    CALL STForceVector_(test=st, term1=DEL_X_ALL, c=v, crank=Vector, &
                        ans=ans3, dim1=d1, dim2=d2, dim3=d3)
  CASE (11)
    CALL STForceVector_(test=st, term1=DEL_X_ALL, c=m, crank=Matrix, &
                        ans=ans4, dim1=d1, dim2=d2, dim3=d3, dim4=d4)
  CASE (12)
    CALL STForceVector_(test=st, term1=DEL_X_ALL, c1=s, c1rank=Scalar, &
                        c2=s, c2rank=Scalar, ans=ans2, nrow=d1, ncol=d2)
  CASE (13)
    CALL STForceVector_(test=st, term1=DEL_X_ALL, c1=s, c1rank=Scalar, &
                        c2=v, c2rank=Vector, ans=ans3, dim1=d1, dim2=d2, &
                        dim3=d3)
  CASE (14)
    CALL STForceVector_(test=st, term1=DEL_X_ALL, c1=s, c1rank=Scalar, &
                        c2=m, c2rank=Matrix, ans=ans4, dim1=d1, dim2=d2, &
                        dim3=d3, dim4=d4)
  CASE DEFAULT
    ERROR STOP "invalid routine number"
  END SELECT

  ! The sizes are set and ans is zero
  SELECT CASE (num)
  CASE (8, 9, 12)
    isok = ALL([d1, d2] .EQ. [2, 3]) .AND. ALL(ABS(ans2) .LT. 1.0E-12_DFP)
  CASE (10, 13)
    isok = ALL([d1, d2, d3] .EQ. [2, 2, 3]) &
           .AND. ALL(ABS(ans3) .LT. 1.0E-12_DFP)
  CASE (11, 14)
    isok = ALL([d1, d2, d3, d4] .EQ. [2, 2, 2, 3]) &
           .AND. ALL(ABS(ans4) .LT. 1.0E-12_DFP)
  CASE DEFAULT
  END SELECT

  IF (isok) PRINT "(A)", okmsg
END SUBROUTINE CallRoutine

END PROGRAM main
