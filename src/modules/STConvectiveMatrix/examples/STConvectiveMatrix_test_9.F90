!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: STConvectiveMatrix with DEL_X_ALL for both terms and in block form
!
! One linear triangle (0,0), (1,0), (0,1) with one space point, one time
! point and one constant time function. With c = [3, 5]:
!
! dN/dx = [-1, 1, 0], dN/dy = [-1, 0, 1], c . grad N = [-8, 3, 5]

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
! each row is (term1, term2) with DEL_X_ALL, then the same with DEL_X
INTEGER(I4B), PARAMETER :: pairs(4, 5) = &
  RESHAPE([DEL_NONE, DEL_X_ALL, DEL_NONE, DEL_X, &
           DEL_X_ALL, DEL_NONE, DEL_X, DEL_NONE, &
           DEL_t, DEL_X_ALL, DEL_t, DEL_X, &
           DEL_X_ALL, DEL_t, DEL_X, DEL_t, &
           DEL_X_ALL, DEL_X_ALL, DEL_X, DEL_X], [4, 5])
TYPE(STElemShapeData_) :: st(1)
TYPE(FEVariable_) :: c, r
REAL(DFP) :: dNdx(3), dNdy(3), cgrad(3)

CALL STTriangle(dt, area, st(1))
c = NodalVariable([3.0_DFP, 5.0_DFP], TypeFEVariableVector, &
                  TypeFEVariableConstant)
r = NodalVariable(rho, TypeFEVariableScalar, TypeFEVariableConstant)
dNdx = [-1.0_DFP, 1.0_DFP, 0.0_DFP]
dNdy = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
cgrad = 3.0_DFP * dNdx + 5.0_DFP * dNdy

! Test 1: velocity c, DEL_X_ALL for both terms, projection on trial
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  REAL(DFP) :: ref(6, 3)

  ref(1:3, :) = area * dt * Outer(dNdx, cgrad)
  ref(4:6, :) = area * dt * Outer(dNdy, cgrad)

  ans = STConvectiveMatrix(test=st, trial=st, c=c, &
                           crank=TypeFEVariableVector, &
                           term1=DEL_X_ALL, term2=DEL_X_ALL, opt=1)
  CALL Check(ans, RESHAPE(ref, [6, 3, 1, 1]), "c: projecton=trial")
END BLOCK

! Test 2: velocity c, DEL_X_ALL for both terms, projection on test
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  REAL(DFP) :: ref(3, 6)

  ref(:, 1:3) = area * dt * Outer(cgrad, dNdx)
  ref(:, 4:6) = area * dt * Outer(cgrad, dNdy)

  ans = STConvectiveMatrix(test=st, trial=st, c=c, &
                           crank=TypeFEVariableVector, &
                           term1=DEL_X_ALL, term2=DEL_X_ALL, opt=2, &
                           projecton="test")
  CALL Check(ans, RESHAPE(ref, [3, 6, 1, 1]), "c: projecton=test, opt=2")
END BLOCK

! Test 3: block form, DEL_X_ALL gives the same matrix as DEL_X
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :), ref(:, :, :, :)
  INTEGER(I4B) :: ii, iopt

  DO ii = 1, SIZE(pairs, 2)
    DO iopt = 1, 2
      ans = STConvectiveMatrix(test=st, trial=st, c1=r, c2=c, &
                               c1rank=TypeFEVariableScalar, &
                               c2rank=TypeFEVariableVector, &
                               term1=pairs(1, ii), term2=pairs(2, ii), &
                               opt=[iopt])
      ref = STConvectiveMatrix(test=st, trial=st, c1=r, c2=c, &
                               c1rank=TypeFEVariableScalar, &
                               c2rank=TypeFEVariableVector, &
                               term1=pairs(3, ii), term2=pairs(4, ii), &
                               opt=[iopt])
      CALL Check(ans, ref, "block form: DEL_X_ALL")
    END DO
  END DO
END BLOCK

CONTAINS

! ans must be allocated and equal to ref
SUBROUTINE Check(ans, ref, msg)
  REAL(DFP), ALLOCATABLE, INTENT(IN) :: ans(:, :, :, :)
  REAL(DFP), INTENT(IN) :: ref(:, :, :, :)
  CHARACTER(*), INTENT(IN) :: msg

  IF (.NOT. ALLOCATED(ans)) THEN
    CALL OK(.FALSE., msg//": result is not allocated")
    RETURN
  END IF

  IF (ANY(SHAPE(ans) .NE. SHAPE(ref))) THEN
    CALL OK(.FALSE., msg//": wrong shape")
    RETURN
  END IF

  CALL OK(MAXVAL(ABS(ans - ref)) .LT. tol, msg)
END SUBROUTINE Check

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
