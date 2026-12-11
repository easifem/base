!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: STConvectiveMatrix with DEL_X_ALL and no opt uses opt = 1
!
! One linear triangle (0,0), (1,0), (0,1) with one space point, one time
! point and one constant time function. opt = 1 stacks the x and y blocks
! by rows, so the space matrix is 6 x 3. Any other opt gives 3 x 6.

PROGRAM main
USE BaseType, ONLY: DEL_NONE
USE BaseType, ONLY: DEL_t
USE BaseType, ONLY: DEL_X
USE BaseType, ONLY: DEL_X_ALL
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: STElemShapeData_
USE BaseType, ONLY: TypeFEVariableConstant
USE BaseType, ONLY: TypeFEVariableScalar
USE BaseType, ONLY: TypeFEVariableVector
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE STConvectiveMatrix_Method, ONLY: STConvectiveMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: dt = 0.4_DFP, area = 0.5_DFP, rho = 2.0_DFP
INTEGER(I4B), PARAMETER :: pairs(2, 4) = &
  RESHAPE([DEL_NONE, DEL_X_ALL, DEL_X_ALL, DEL_NONE, &
           DEL_t, DEL_X_ALL, DEL_X_ALL, DEL_t], [2, 4])
TYPE(STElemShapeData_) :: st(1)
TYPE(FEVariable_) :: c, r

CALL STTriangle(dt, area, st(1))
c = NodalVariable([3.0_DFP, 5.0_DFP], TypeFEVariableVector, &
                  TypeFEVariableConstant)
r = NodalVariable(rho, TypeFEVariableScalar, TypeFEVariableConstant)

! Test 1: values of N_I dN_J/dx and N_I dN_J/dy, stacked by rows
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  REAL(DFP) :: ref(6, 3)

  ref(1:3, :) = SPREAD([-1.0_DFP, 1.0_DFP, 0.0_DFP], 1, 3)
  ref(4:6, :) = SPREAD([-1.0_DFP, 0.0_DFP, 1.0_DFP], 1, 3)
  ref = ref * area * dt / 3.0_DFP

  ans = STConvectiveMatrix(test=st, trial=st, term1=DEL_NONE, &
                           term2=DEL_X_ALL)
  CALL Check(ans, RESHAPE(ref, [6, 3, 1, 1]), "DEL_NONE, DEL_X_ALL")
END BLOCK

! Test 2: no coefficient and scalar coefficient, default is opt = 1
BLOCK
  INTEGER(I4B) :: ii, t1, t2

  DO ii = 1, SIZE(pairs, 2)
    t1 = pairs(1, ii)
    t2 = pairs(2, ii)
    CALL Check(STConvectiveMatrix(test=st, trial=st, term1=t1, term2=t2), &
               STConvectiveMatrix(test=st, trial=st, term1=t1, term2=t2, &
                                  opt=1), "no coefficient")
    CALL Check(STConvectiveMatrix(test=st, trial=st, c=r, &
                                  crank=TypeFEVariableScalar, &
                                  term1=t1, term2=t2), &
               STConvectiveMatrix(test=st, trial=st, c=r, &
                                  crank=TypeFEVariableScalar, &
                                  term1=t1, term2=t2, opt=1), "scalar c")
  END DO
END BLOCK

! Test 3: velocity c, default is opt = 1
BLOCK
  CALL Check(STConvectiveMatrix(test=st, trial=st, c=c, &
                                crank=TypeFEVariableVector, &
                                term1=DEL_X_ALL, term2=DEL_X), &
             STConvectiveMatrix(test=st, trial=st, c=c, &
                                crank=TypeFEVariableVector, &
                                term1=DEL_X_ALL, term2=DEL_X, opt=1), &
             "c: DEL_X_ALL, DEL_X")
  CALL Check(STConvectiveMatrix(test=st, trial=st, c=c, &
                                crank=TypeFEVariableVector, &
                                term1=DEL_X, term2=DEL_X_ALL), &
             STConvectiveMatrix(test=st, trial=st, c=c, &
                                crank=TypeFEVariableVector, &
                                term1=DEL_X, term2=DEL_X_ALL, opt=1), &
             "c: DEL_X, DEL_X_ALL")
END BLOCK

! Test 4: rho and velocity, default is opt = 1
BLOCK
  CALL Check(STConvectiveMatrix(test=st, trial=st, c1=r, c2=c, &
                                c1rank=TypeFEVariableScalar, &
                                c2rank=TypeFEVariableVector, &
                                term1=DEL_X_ALL, term2=DEL_X), &
             STConvectiveMatrix(test=st, trial=st, c1=r, c2=c, &
                                c1rank=TypeFEVariableScalar, &
                                c2rank=TypeFEVariableVector, &
                                term1=DEL_X_ALL, term2=DEL_X, opt=1), &
             "rho c: DEL_X_ALL, DEL_X")
  CALL Check(STConvectiveMatrix(test=st, trial=st, c1=r, c2=c, &
                                c1rank=TypeFEVariableScalar, &
                                c2rank=TypeFEVariableVector, &
                                term1=DEL_X, term2=DEL_X_ALL), &
             STConvectiveMatrix(test=st, trial=st, c1=r, c2=c, &
                                c1rank=TypeFEVariableScalar, &
                                c2rank=TypeFEVariableVector, &
                                term1=DEL_X, term2=DEL_X_ALL, opt=1), &
             "rho c: DEL_X, DEL_X_ALL")
  CALL Check(STConvectiveMatrix(test=st, trial=st, c1=r, c2=c, &
                                c1rank=TypeFEVariableScalar, &
                                c2rank=TypeFEVariableVector, &
                                term1=DEL_X_ALL, term2=DEL_X_ALL, &
                                projecton="test"), &
             STConvectiveMatrix(test=st, trial=st, c1=r, c2=c, &
                                c1rank=TypeFEVariableScalar, &
                                c2rank=TypeFEVariableVector, &
                                term1=DEL_X_ALL, term2=DEL_X_ALL, &
                                projecton="test", opt=1), &
             "rho c: DEL_X_ALL, DEL_X_ALL")
END BLOCK

! Test 5: opt other than 1 is the column layout, it makes no copies
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STConvectiveMatrix(test=st, trial=st, term1=DEL_NONE, &
                           term2=DEL_X_ALL, opt=3)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 6, 1, 1]), "opt=3: column layout")
END BLOCK

CONTAINS

! ans must be a 6 x 3 x 1 x 1 array equal to ref
SUBROUTINE Check(ans, ref, msg)
  REAL(DFP), INTENT(IN) :: ans(:, :, :, :), ref(:, :, :, :)
  CHARACTER(*), INTENT(IN) :: msg

  IF (ALL(SHAPE(ans) .EQ. [6, 3, 1, 1]) .AND. &
      ALL(SHAPE(ref) .EQ. [6, 3, 1, 1])) THEN
    CALL OK(MAXVAL(ABS(ans - ref)) .LT. tol, msg//": default opt is 1")
  ELSE
    CALL OK(.FALSE., msg//": shape")
  END IF
END SUBROUTINE Check

! Linear triangle with one space point, one time point and one time
! function T = 1. The space weight is triArea and the time weight is ht.
! dNTdt is made up, so that the time derivative terms are not zero.
SUBROUTINE STTriangle(ht, triArea, obj)
  REAL(DFP), INTENT(IN) :: ht, triArea
  TYPE(STElemShapeData_), INTENT(INOUT) :: obj

  obj%nsd = 2
  obj%xidim = 2
  obj%nns = 3
  obj%nips = 1
  obj%nnt = 1
  obj%wt = 1.0_DFP
  obj%jt = ht
  obj%T = [1.0_DFP]
  obj%dTdTheta = [0.0_DFP]
  ALLOCATE (obj%N(3, 1), obj%dNdXt(3, 2, 1), obj%ws(1), obj%js(1), &
            obj%thickness(1), obj%dNTdt(3, 1, 1), obj%dNTdXt(3, 1, 2, 1))
  obj%ws = 1.0_DFP
  obj%js = triArea
  obj%thickness = 1.0_DFP
  obj%N = 1.0_DFP / 3.0_DFP
  obj%dNdXt(:, 1, 1) = [-1.0_DFP, 1.0_DFP, 0.0_DFP]
  obj%dNdXt(:, 2, 1) = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
  obj%dNTdt(:, 1, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  obj%dNTdXt(:, 1, :, 1) = obj%dNdXt(:, :, 1)
END SUBROUTINE STTriangle

END PROGRAM main
