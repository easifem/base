!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: STForceVector_ with a coefficient that has too many components
!
! A vector coefficient can have at most 3 components, a matrix
! coefficient at most 3 rows and 3 columns. A debug build of the library
! stops with an error if the coefficient is larger. A release build does
! not check the size, so there the tests are skipped.
!
! The error stops the program. So the program runs itself once for each
! routine, with the number of the routine as the argument, and checks the
! exit status and the output. Routine 8, with an unsupported `term1`,
! tells if the library is a debug build.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: DEL_NONE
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

INTEGER(I4B), PARAMETER :: nums(8) = [3, 4, 6, 7, 10, 11, 13, 14]
CHARACTER(16) :: arg
CHARACTER(8) :: label
LOGICAL(LGT) :: isDebug
INTEGER(I4B) :: ii

IF (COMMAND_ARGUMENT_COUNT() .EQ. 0) THEN
  isDebug = IsStopped(8, "term1 is not supported")
  DO ii = 1, SIZE(nums)
    WRITE (label, "(I0)") nums(ii)
    IF (isDebug) THEN
      CALL OK(IsStopped(nums(ii), "has too many"), &
              "obj_STForceVector_"//TRIM(label)//": large coefficient")
    ELSE
      CALL OK(.TRUE., &
              "obj_STForceVector_"//TRIM(label)//": skipped, release build")
    END IF
  END DO
ELSE
  CALL GET_COMMAND_ARGUMENT(1, arg)
  READ (arg, *) ii
  CALL CallRoutine(ii)
END IF

CONTAINS

!> Runs this program for one routine. True if it stops with the message.
FUNCTION IsStopped(num, msg) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: num
  !! number of the routine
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
  logfile = "/tmp/STForceVector_test_11-"//TRIM(stamp)//"-"//TRIM(numstr)

  status = 0
  CALL EXECUTE_COMMAND_LINE( &
    '"'//TRIM(exe)//'" '//TRIM(numstr)//' > "'//logfile//'" 2>&1', &
    exitstat=status, cmdstat=cmdstatus, cmdmsg=message)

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

!> Calls one routine with a coefficient of size 4
SUBROUTINE CallRoutine(num)
  INTEGER(I4B), INTENT(IN) :: num
  !! number of the routine
  TYPE(STElemShapeData_) :: st(1)
  TYPE(FEVariable_) :: s, v, m
  REAL(DFP) :: vec(4), mat(4, 4)
  REAL(DFP) :: ans2(4, 4), ans3(4, 4, 4), ans4(4, 4, 4, 4)
  INTEGER(I4B) :: d1, d2, d3, d4

  st(1)%nsd = 1
  st(1)%xidim = 1
  st(1)%nns = 1
  st(1)%nnt = 1
  st(1)%nips = 1
  st(1)%N = RESHAPE([1.0_DFP], [1, 1])
  st(1)%T = [1.0_DFP]
  st(1)%ws = [1.0_DFP]
  st(1)%js = [1.0_DFP]
  st(1)%thickness = [1.0_DFP]
  st(1)%wt = 1.0_DFP
  st(1)%jt = 1.0_DFP

  vec = 1.0_DFP
  mat = 1.0_DFP
  s = NodalVariable(2.0_DFP, Scalar, Constant)
  v = NodalVariable(vec, Vector, Constant)
  m = NodalVariable(mat, Matrix, Constant)
  ans2 = 0.0_DFP
  ans3 = 0.0_DFP
  ans4 = 0.0_DFP

  SELECT CASE (num)
  CASE (3)
    CALL STForceVector_(test=st, c=v, crank=Vector, ans=ans3, dim1=d1, &
                        dim2=d2, dim3=d3)
  CASE (4)
    CALL STForceVector_(test=st, c=m, crank=Matrix, ans=ans4, dim1=d1, &
                        dim2=d2, dim3=d3, dim4=d4)
  CASE (6)
    CALL STForceVector_(test=st, c1=s, c1rank=Scalar, c2=v, &
                        c2rank=Vector, ans=ans3, dim1=d1, dim2=d2, dim3=d3)
  CASE (7)
    CALL STForceVector_(test=st, c1=s, c1rank=Scalar, c2=m, &
                        c2rank=Matrix, ans=ans4, dim1=d1, dim2=d2, &
                        dim3=d3, dim4=d4)
  CASE (8)
    CALL STForceVector_(test=st, term1=DEL_X_ALL, ans=ans2, nrow=d1, &
                        ncol=d2)
  CASE (10)
    CALL STForceVector_(test=st, term1=DEL_NONE, c=v, crank=Vector, &
                        ans=ans3, dim1=d1, dim2=d2, dim3=d3)
  CASE (11)
    CALL STForceVector_(test=st, term1=DEL_NONE, c=m, crank=Matrix, &
                        ans=ans4, dim1=d1, dim2=d2, dim3=d3, dim4=d4)
  CASE (13)
    CALL STForceVector_(test=st, term1=DEL_NONE, c1=s, c1rank=Scalar, &
                        c2=v, c2rank=Vector, ans=ans3, dim1=d1, dim2=d2, &
                        dim3=d3)
  CASE (14)
    CALL STForceVector_(test=st, term1=DEL_NONE, c1=s, c1rank=Scalar, &
                        c2=m, c2rank=Matrix, ans=ans4, dim1=d1, dim2=d2, &
                        dim3=d3, dim4=d4)
  CASE DEFAULT
    ERROR STOP "invalid routine number"
  END SELECT
END SUBROUTINE CallRoutine

END PROGRAM main
