!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: Space-time force vector from separate space and time data
!
! The space element is linear on [-1, 1], the time element is linear on
! [0, 1]. Each has two Gauss points, so every integral below is exact.
! The time Jacobian is 1/2, the space Jacobian is 1.
!
! Without a coefficient, ans(I, a) = 1/2 for all I and a.
! The coefficients are constants: c = 2, c1 = 2, c2 = 3, v = [1, 2].
!
! Tests 6 and 7 call the routines without `scale`. They check that the
! default scale is 1.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE FEVariable_Method, ONLY: ASSIGNMENT(=)
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE STForceVector_Method, ONLY: STForceVector_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: v(2) = [1.0_DFP, 2.0_DFP]
TYPE(ElemShapeData_) :: es, et
TYPE(FEVariable_) :: c, c1, c2, cv
REAL(DFP) :: f0(2, 2)

CALL MakeSpaceTime(es, et)
c = NodalVariable(2.0_DFP, Scalar, Constant)
c1 = NodalVariable(2.0_DFP, Scalar, Constant)
c2 = NodalVariable(3.0_DFP, Scalar, Constant)
cv = NodalVariable(v, Vector, Constant)
f0 = 0.5_DFP

! Test 1: no coefficient, with scale
BLOCK
  REAL(DFP) :: ans(3, 3)
  INTEGER(I4B) :: nrow, ncol
  ans = -1.0_DFP
  CALL STForceVector_(testSpace=es, testTime=et, ans=ans, nrow=nrow, &
                      ncol=ncol, scale=2.0_DFP)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "no coefficient: nrow, ncol")
  CALL CheckMat(ans(1:2, 1:2), 2.0_DFP * f0, "no coefficient: scale")
  CALL OK(ALL(ans(3, :) .EQ. -1.0_DFP), &
          "no coefficient: rest of ans is not changed")
END BLOCK

! Test 2: scalar c, with addContribution
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol
  ans = 1.0_DFP
  CALL STForceVector_(testSpace=es, testTime=et, c=c, crank=Scalar, &
                      ans=ans, nrow=nrow, ncol=ncol, addContribution=.TRUE.)
  CALL CheckMat(ans, 1.0_DFP + 2.0_DFP * f0, "scalar c: addContribution")
END BLOCK

! Test 3: vector c
BLOCK
  REAL(DFP) :: ans(2, 2, 2)
  INTEGER(I4B) :: dim1, dim2, dim3, ii
  LOGICAL(LGT) :: isok
  CALL STForceVector_(testSpace=es, testTime=et, c=cv, crank=Vector, &
                      ans=ans, dim1=dim1, dim2=dim2, dim3=dim3)
  isok = ALL([dim1, dim2, dim3] .EQ. 2)
  DO ii = 1, 2
    isok = isok .AND. ALL(ABS(ans(ii, :, :) - v(ii) * f0) .LT. tol)
  END DO
  CALL OK(isok, "vector c")
END BLOCK

! Test 4: two scalars c1 and c2
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol
  CALL STForceVector_(testSpace=es, testTime=et, c1=c1, c1rank=Scalar, &
                      c2=c2, c2rank=Scalar, ans=ans, nrow=nrow, &
                      ncol=ncol, scale=0.5_DFP)
  CALL CheckMat(ans, 3.0_DFP * f0, "scalars c1, c2: scale")
END BLOCK

! Test 5: c given at the quadrature points, c(ips, ipt), with scale
BLOCK
  REAL(DFP) :: ans(2, 2), cq(2, 2), ref(2, 2), xi
  INTEGER(I4B) :: nrow, ncol
  cq = 2.0_DFP
  CALL STForceVector_(testSpace=es, testTime=et, c=cq, ans=ans, &
                      nrow=nrow, ncol=ncol, scale=1.0_DFP)
  CALL CheckMat(ans, 2.0_DFP * f0, "c at quadrature points: constant")
  ! c is 1 at the first time point and 0 at the second one
  cq(:, 1) = 1.0_DFP
  cq(:, 2) = 0.0_DFP
  CALL STForceVector_(testSpace=es, testTime=et, c=cq, ans=ans, &
                      nrow=nrow, ncol=ncol, scale=1.0_DFP)
  xi = -1.0_DFP / SQRT(3.0_DFP)
  ref(:, 1) = 0.25_DFP * (1.0_DFP - xi)
  ref(:, 2) = 0.25_DFP * (1.0_DFP + xi)
  CALL CheckMat(ans, ref, "c at quadrature points: variable")
END BLOCK

! Test 6: no coefficient, without scale
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol
  CALL STForceVector_(testSpace=es, testTime=et, ans=ans, nrow=nrow, &
                      ncol=ncol)
  CALL CheckMat(ans, f0, "no coefficient: default scale")
END BLOCK

! Test 7: c at the quadrature points, without scale
BLOCK
  REAL(DFP) :: ans(2, 2), cq(2, 2)
  INTEGER(I4B) :: nrow, ncol
  cq = 2.0_DFP
  CALL STForceVector_(testSpace=es, testTime=et, c=cq, ans=ans, &
                      nrow=nrow, ncol=ncol)
  CALL CheckMat(ans, 2.0_DFP * f0, &
                "c at quadrature points: default scale")
END BLOCK

CONTAINS

!> Linear space element on [-1, 1] and linear time element on [0, 1],
! each with two Gauss points
SUBROUTINE MakeSpaceTime(space, time)
  TYPE(ElemShapeData_), INTENT(INOUT) :: space
  !! shape data in space
  TYPE(ElemShapeData_), INTENT(INOUT) :: time
  !! shape data in time
  REAL(DFP) :: xi(2), nmat(2, 2)

  xi = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  nmat(1, :) = 0.5_DFP * (1.0_DFP - xi)
  nmat(2, :) = 0.5_DFP * (1.0_DFP + xi)

  space%nsd = 1
  space%xidim = 1
  space%nns = 2
  space%nips = 2
  space%N = nmat
  space%ws = [1.0_DFP, 1.0_DFP]
  space%js = [1.0_DFP, 1.0_DFP]
  space%thickness = [1.0_DFP, 1.0_DFP]

  time%nsd = 1
  time%xidim = 1
  time%nns = 2
  time%nips = 2
  time%N = nmat
  time%ws = [1.0_DFP, 1.0_DFP]
  time%js = [0.5_DFP, 0.5_DFP]
  time%thickness = [1.0_DFP, 1.0_DFP]
END SUBROUTINE MakeSpaceTime

!> Checks shape and values of a 2D result
SUBROUTINE CheckMat(ans, ref, label)
  REAL(DFP), INTENT(IN) :: ans(:, :)
  !! computed result
  REAL(DFP), INTENT(IN) :: ref(:, :)
  !! expected result
  CHARACTER(*), INTENT(IN) :: label
  !! label of the check
  LOGICAL(LGT) :: isok

  isok = ALL(SHAPE(ans) .EQ. SHAPE(ref))
  IF (isok) isok = ALL(ABS(ans - ref) .LT. tol)
  CALL OK(isok, label)
END SUBROUTINE CheckMat

END PROGRAM main
