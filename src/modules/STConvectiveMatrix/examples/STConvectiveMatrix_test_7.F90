!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: STConvectiveMatrix without projecton uses projecton = "trial"
!
! One linear triangle (0,0), (1,0), (0,1) with one space point, one time
! point and one constant time function. With c = [3, 5]:
!
! dN/dx = [-1, 1, 0] and c . grad N = [-8, 3, 5]
!
! The projections on trial and on test give different matrices here.

PROGRAM main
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
TYPE(STElemShapeData_) :: st(1)
TYPE(FEVariable_) :: c, r
REAL(DFP) :: dNdx(3), dNdy(3), cgrad(3), onTrial(3, 3)

CALL STTriangle(dt, area, st(1))
c = NodalVariable([3.0_DFP, 5.0_DFP], TypeFEVariableVector, &
                  TypeFEVariableConstant)
r = NodalVariable(rho, TypeFEVariableScalar, TypeFEVariableConstant)
dNdx = [-1.0_DFP, 1.0_DFP, 0.0_DFP]
dNdy = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
cgrad = 3.0_DFP * dNdx + 5.0_DFP * dNdy

! onTrial(I, J) = int dN_I/dx (c . grad N_J)
onTrial = area * dt * Outer(dNdx, cgrad)

! Test 1: velocity c, the default is "trial"
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STConvectiveMatrix(test=st, trial=st, c=c, &
                           crank=TypeFEVariableVector, term1=DEL_X, &
                           term2=DEL_X)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 3, 1, 1]), "c: shape")
  CALL OK(MAXVAL(ABS(ans(:, :, 1, 1) - onTrial)) .LT. tol, &
          "c: default is trial")

  ans = STConvectiveMatrix(test=st, trial=st, c=c, &
                           crank=TypeFEVariableVector, term1=DEL_X, &
                           term2=DEL_X, projecton="test")
  CALL OK(MAXVAL(ABS(ans(:, :, 1, 1) - TRANSPOSE(onTrial))) .LT. tol, &
          "c: projecton=test")
END BLOCK

! Test 2: rho and velocity, the default is "trial"
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STConvectiveMatrix(test=st, trial=st, c1=r, c2=c, &
                           c1rank=TypeFEVariableScalar, &
                           c2rank=TypeFEVariableVector, term1=DEL_X, &
                           term2=DEL_X)
  CALL OK(MAXVAL(ABS(ans(:, :, 1, 1) - rho * onTrial)) .LT. tol, &
          "rho c: default is trial")
END BLOCK

! Test 3: rho and velocity with DEL_X_ALL on both sides
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STConvectiveMatrix(test=st, trial=st, c1=r, c2=c, &
                           c1rank=TypeFEVariableScalar, &
                           c2rank=TypeFEVariableVector, term1=DEL_X_ALL, &
                           term2=DEL_X_ALL, opt=1)
  CALL OK(ALL(SHAPE(ans) .EQ. [6, 3, 1, 1]), "rho c, DEL_X_ALL: shape")
  CALL OK(MAXVAL(ABS(ans(1:3, :, 1, 1) - rho * onTrial)) .LT. tol, &
          "rho c, DEL_X_ALL: default is trial, x block")
  CALL OK(MAXVAL(ABS(ans(4:6, :, 1, 1) &
                     - rho * area * dt * Outer(dNdy, cgrad))) .LT. tol, &
          "rho c, DEL_X_ALL: default is trial, y block")
END BLOCK

! Test 4: block form with opt(1) = 1 and 2, block (1, 1) is
! rho c_x dN_I/dx (c . grad N_J)
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  INTEGER(I4B) :: iopt

  DO iopt = 1, 2
    ans = STConvectiveMatrix(test=st, trial=st, c1=r, c2=c, &
                             c1rank=TypeFEVariableScalar, &
                             c2rank=TypeFEVariableVector, term1=DEL_X, &
                             term2=DEL_X, opt=[iopt])
    CALL OK(ALL(SHAPE(ans) .EQ. [6, 6, 1, 1]), "block form: shape")
    CALL OK(MAXVAL(ABS(ans(1:3, 1:3, 1, 1) &
                       - 3.0_DFP * rho * onTrial)) .LT. tol, &
            "block form: default is trial")
  END DO
END BLOCK

CONTAINS

! E(I, J) = a(I) b(J)
FUNCTION Outer(a, b) RESULT(E)
  REAL(DFP), INTENT(IN) :: a(:), b(:)
  REAL(DFP) :: E(SIZE(a), SIZE(b))
  INTEGER(I4B) :: jj

  DO jj = 1, SIZE(b)
    E(:, jj) = a * b(jj)
  END DO
END FUNCTION Outer

! Linear triangle with one space point, one time point and one time
! function T = 1. The space weight is triArea and the time weight is ht.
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
  obj%dNTdt = 0.0_DFP
  obj%dNTdXt(:, 1, :, 1) = obj%dNdXt(:, :, 1)
END SUBROUTINE STTriangle

END PROGRAM main
