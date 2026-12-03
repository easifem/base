!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: Space-time normal force vector with scalar and vector data
!
! The space element is a linear line element on [-1, 1] in 2D, with the
! normal n = [0, 1] at both Gauss points. The time element is linear on
! [0, 1]. Each has two Gauss points, so every integral below is exact.
!
! The vector is c = [5, 2], so c . n = 2. Without c,
! int int N^I T_a ds dt = 1/2. So ans(I, a) = 1 for c alone and
! ans(I, a) = 3 when the scalar c1 = 3 is also given.
!
! Each routine is called with separate space and time data, and with a
! vector of space-time data.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: STElemShapeData_
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE FEVariable_Method, ONLY: ASSIGNMENT(=)
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE STForceVectorNormal_Method, ONLY: STForceVectorNormal_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: cvec(2) = [5.0_DFP, 2.0_DFP]
TYPE(ElemShapeData_) :: es, et
TYPE(STElemShapeData_) :: st(2)
TYPE(FEVariable_) :: c, c1

CALL MakeData(es, et, st)
c = NodalVariable(cvec, Vector, Constant)
c1 = NodalVariable(3.0_DFP, Scalar, Constant)

! Test 1: real vector c, space and time data
BLOCK
  REAL(DFP) :: ans(3, 3)
  INTEGER(I4B) :: nrow, ncol
  ans = -1.0_DFP
  CALL STForceVectorNormal_(testSpace=es, testTime=et, c=cvec, ans=ans, &
                            nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "real c, space-time: nrow, ncol")
  CALL CheckMat(ans(1:2, 1:2), 1.0_DFP, "real c, space and time")
  CALL OK(ALL(ans(3, :) .EQ. -1.0_DFP), &
          "real c, space and time: rest of ans is not changed")
END BLOCK

! Test 2: real vector c, space-time data, scale and addContribution
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol
  ans = 1.0_DFP
  CALL STForceVectorNormal_(test=st, c=cvec, ans=ans, nrow=nrow, &
                            ncol=ncol, scale=2.0_DFP, addContribution=.TRUE.)
  CALL CheckMat(ans, 3.0_DFP, "real c, space-time: scale, add")
END BLOCK

! Test 3: vector FEVariable c
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol
  CALL STForceVectorNormal_(testSpace=es, testTime=et, c=c, crank=Vector, &
                            ans=ans, nrow=nrow, ncol=ncol)
  CALL CheckMat(ans, 1.0_DFP, "FEVariable c, space and time")
  CALL STForceVectorNormal_(test=st, c=c, crank=Vector, ans=ans, &
                            nrow=nrow, ncol=ncol)
  CALL CheckMat(ans, 1.0_DFP, "FEVariable c, space-time")
END BLOCK

! Test 4: scalar c1 times real vector c2
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol
  CALL STForceVectorNormal_(testSpace=es, testTime=et, c1=c1, &
                            c1rank=Scalar, c2=cvec, ans=ans, nrow=nrow, &
                            ncol=ncol)
  CALL CheckMat(ans, 3.0_DFP, "c1, real c2, space and time")
  CALL STForceVectorNormal_(test=st, c1=c1, c1rank=Scalar, c2=cvec, &
                            ans=ans, nrow=nrow, ncol=ncol)
  CALL CheckMat(ans, 3.0_DFP, "c1, real c2, space-time")
END BLOCK

! Test 5: scalar c1 times vector FEVariable c2
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol
  CALL STForceVectorNormal_(testSpace=es, testTime=et, c1=c1, &
                            c1rank=Scalar, c2=c, c2rank=Vector, ans=ans, &
                            nrow=nrow, ncol=ncol)
  CALL CheckMat(ans, 3.0_DFP, "c1, FEVariable c2, space and time")
  CALL STForceVectorNormal_(test=st, c1=c1, c1rank=Scalar, c2=c, &
                            c2rank=Vector, ans=ans, nrow=nrow, ncol=ncol)
  CALL CheckMat(ans, 3.0_DFP, "c1, FEVariable c2, space-time")
END BLOCK

CONTAINS

!> Linear line element in 2D with normal [0, 1], and linear time
! element on [0, 1]. Both are given as separate space and time data
! and as a vector of space-time data.
SUBROUTINE MakeData(space, time, obj)
  TYPE(ElemShapeData_), INTENT(INOUT) :: space
  !! shape data in space
  TYPE(ElemShapeData_), INTENT(INOUT) :: time
  !! shape data in time
  TYPE(STElemShapeData_), INTENT(INOUT) :: obj(:)
  !! space-time shape data, two time points
  REAL(DFP) :: xi(2), nmat(2, 2), nrm(2, 2)
  INTEGER(I4B) :: ipt

  xi = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  nmat(1, :) = 0.5_DFP * (1.0_DFP - xi)
  nmat(2, :) = 0.5_DFP * (1.0_DFP + xi)
  nrm(1, :) = 0.0_DFP
  nrm(2, :) = 1.0_DFP

  space%nsd = 2
  space%xidim = 1
  space%nns = 2
  space%nips = 2
  space%N = nmat
  space%ws = [1.0_DFP, 1.0_DFP]
  space%js = [1.0_DFP, 1.0_DFP]
  space%thickness = [1.0_DFP, 1.0_DFP]
  space%normal = nrm

  time%nsd = 1
  time%xidim = 1
  time%nns = 2
  time%nips = 2
  time%N = nmat
  time%ws = [1.0_DFP, 1.0_DFP]
  time%js = [0.5_DFP, 0.5_DFP]
  time%thickness = [1.0_DFP, 1.0_DFP]

  DO ipt = 1, 2
    obj(ipt)%nsd = 2
    obj(ipt)%xidim = 1
    obj(ipt)%nns = 2
    obj(ipt)%nips = 2
    obj(ipt)%nnt = 2
    obj(ipt)%N = nmat
    obj(ipt)%ws = [1.0_DFP, 1.0_DFP]
    obj(ipt)%js = [1.0_DFP, 1.0_DFP]
    obj(ipt)%thickness = [1.0_DFP, 1.0_DFP]
    obj(ipt)%normal = nrm
    obj(ipt)%T = nmat(:, ipt)
    obj(ipt)%wt = 1.0_DFP
    obj(ipt)%jt = 0.5_DFP
  END DO
END SUBROUTINE MakeData

!> Checks that all entries of a 2 x 2 result equal val
SUBROUTINE CheckMat(ans, val, label)
  REAL(DFP), INTENT(IN) :: ans(:, :)
  !! computed result
  REAL(DFP), INTENT(IN) :: val
  !! expected value of every entry
  CHARACTER(*), INTENT(IN) :: label
  !! label of the check
  LOGICAL(LGT) :: isok

  isok = ALL(SHAPE(ans) .EQ. [2, 2])
  IF (isok) isok = ALL(ABS(ans - val) .LT. tol)
  CALL OK(isok, label)
END SUBROUTINE CheckMat

END PROGRAM main
