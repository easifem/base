!> author: Vikas Sharma, Ph. D.
! date: 2026-12-27
! summary: SUPG parameter when the arrays are larger than the stored data

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE BaseType, ONLY: SpaceTime => TypeFEVariableSpaceTime
USE BaseType, ONLY: STElemShapeData_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE ElemShapeData_Method, ONLY: ALLOCATE
USE ElemShapeData_Method, ONLY: GetSUPGParam
USE ElemShapeData_Method, ONLY: Initiate
USE ElemShapeData_Method, ONLY: LagrangeElemShapeData
USE ElemShapeData_Method, ONLY: Set
USE FEVariable_Method, ONLY: Get
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: QP_Initiate => Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: junk = 7.0_DFP
REAL(DFP), PARAMETER :: lineCoord(1, 2) = RESHAPE([-1.0_DFP, 1.0_DFP], &
                                                  [1, 2])
! space element [0, 2], time element [0, 1]: x = 1 + xi, jt = 1/2
REAL(DFP), PARAMETER :: xst(1, 2, 2) = RESHAPE([0.0_DFP, 2.0_DFP, 0.0_DFP, &
                                                2.0_DFP], [1, 2, 2])
REAL(DFP), PARAMETER :: quadCoord(2, 4) = RESHAPE([-1.0_DFP, -1.0_DFP, &
                        1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP, &
                                                   1.0_DFP], [2, 4])
! rectangle [0, 2] x [0, 1]
REAL(DFP), PARAMETER :: xcell(2, 4) = RESHAPE([0.0_DFP, 0.0_DFP, 2.0_DFP, &
                                               0.0_DFP, 2.0_DFP, 1.0_DFP, &
                                               0.0_DFP, 1.0_DFP], [2, 4])
! nodal values of the level set: y - 1/2 on the cell, x - 1 on the line
REAL(DFP), PARAMETER :: pcell(4) = [-0.5_DFP, -0.5_DFP, 0.5_DFP, 0.5_DFP]
REAL(DFP), PARAMETER :: pline(2) = [-1.0_DFP, 1.0_DFP]
! cell, st: arrays of exact size; cell2, st2: same data in larger arrays
TYPE(ElemShapeData_) :: line, cell, cell2
TYPE(STElemShapeData_), ALLOCATABLE :: st(:), st2(:)
TYPE(QuadraturePoint_) :: quad, cellQuad
INTEGER(I4B) :: ipt
INTEGER(I4B) :: opt
! diffusivity
REAL(DFP), PARAMETER :: nu0 = 0.25_DFP
TYPE(FEVariable_) :: ccell, cline, vcell, vline, nu, tau, tau2

CALL QP_Initiate(obj=quad, elemType=TypeElemNameOpt%line, &
                 domainName="BIUNIT", nips=[2], &
                 quadratureType=qpopt%GaussLegendre)
CALL LagrangeElemShapeData(obj=line, quad=quad, nsd=1, xidim=1, &
                           elemType=TypeElemNameOpt%line, &
                           refelemCoord=lineCoord, domainName="BIUNIT", &
                           order=1)
CALL MakeST(line, st)
CALL MakeST(line, st2)
DO ipt = 1, SIZE(st2)
  CALL AddCapacity(st2(ipt))
END DO

CALL QP_Initiate(obj=cellQuad, elemType=TypeElemNameOpt%quadrangle, &
                 domainName="BIUNIT", nips=[2], &
                 quadratureType=qpopt%GaussLegendre)
CALL LagrangeElemShapeData(obj=cell, quad=cellQuad, nsd=2, xidim=2, &
                           elemType=TypeElemNameOpt%quadrangle, &
                           refelemCoord=quadCoord, domainName="BIUNIT", &
                           order=1)
CALL Set(obj=cell, val=xcell, N=cell%N, dNdXi=cell%dNdXi)
cell2 = cell
CALL AddCapacity(cell2)

ccell = NodalVariable([1.0_DFP, 0.0_DFP], Vector, Constant)
cline = NodalVariable([1.0_DFP], Vector, Constant)
vcell = NodalVariable(pcell, Scalar, Space)
vline = NodalVariable(pline, Scalar, Space)
nu = NodalVariable(nu0, Scalar, Constant)

! tau from the larger arrays is the same as from arrays of exact size
DO opt = 1, 2
  ! Test 1: space, FEVariable nu
  CALL GetSUPGParam(obj=cell, tau=tau, c=ccell, val=vcell, nu=nu, opt=opt)
  CALL GetSUPGParam(obj=cell2, tau=tau2, c=ccell, val=vcell, nu=nu, opt=opt)
  CALL OK(ALL(SHAPE(Get(tau2, Scalar, Space)) .EQ. [4]), &
          "space, FEVariable nu: shape of tau")
  CALL OK(ALL(ABS(Get(tau2, Scalar, Space) - Get(tau, Scalar, Space)) &
              .LT. tol), "space, FEVariable nu: same tau")

  ! Test 2: space, real nu
  CALL GetSUPGParam(obj=cell, tau=tau, c=ccell, val=vcell, nu=nu0, opt=opt)
  CALL GetSUPGParam(obj=cell2, tau=tau2, c=ccell, val=vcell, nu=nu0, opt=opt)
  CALL OK(ALL(SHAPE(Get(tau2, Scalar, Space)) .EQ. [4]), &
          "space, real nu: shape of tau")
  CALL OK(ALL(ABS(Get(tau2, Scalar, Space) - Get(tau, Scalar, Space)) &
              .LT. tol), "space, real nu: same tau")

  ! Test 3: one time point, FEVariable nu
  CALL GetSUPGParam(obj=st(1), tau=tau, c=cline, val=vline, nu=nu, opt=opt)
  CALL GetSUPGParam(obj=st2(1), tau=tau2, c=cline, val=vline, nu=nu, opt=opt)
  CALL OK(ALL(SHAPE(Get(tau2, Scalar, Space)) .EQ. [2]), &
          "one time point, FEVariable nu: shape of tau")
  CALL OK(ALL(ABS(Get(tau2, Scalar, Space) - Get(tau, Scalar, Space)) &
              .LT. tol), "one time point, FEVariable nu: same tau")

  ! Test 4: one time point, real nu
  CALL GetSUPGParam(obj=st(1), tau=tau, c=cline, val=vline, nu=nu0, opt=opt)
  CALL GetSUPGParam(obj=st2(1), tau=tau2, c=cline, val=vline, nu=nu0, opt=opt)
  CALL OK(ALL(SHAPE(Get(tau2, Scalar, Space)) .EQ. [2]), &
          "one time point, real nu: shape of tau")
  CALL OK(ALL(ABS(Get(tau2, Scalar, Space) - Get(tau, Scalar, Space)) &
              .LT. tol), "one time point, real nu: same tau")

  ! Test 5: all time points, FEVariable nu
  CALL GetSUPGParam(obj=st, tau=tau, c=cline, val=vline, nu=nu, opt=opt)
  CALL GetSUPGParam(obj=st2, tau=tau2, c=cline, val=vline, nu=nu, opt=opt)
  CALL OK(ALL(SHAPE(Get(tau2, Scalar, SpaceTime)) .EQ. [2, 2]), &
          "all time points, FEVariable nu: shape of tau")
  CALL OK(ALL(ABS(Get(tau2, Scalar, SpaceTime) - &
                  Get(tau, Scalar, SpaceTime)) &
              .LT. tol), "all time points, FEVariable nu: same tau")

  ! Test 6: all time points, real nu
  CALL GetSUPGParam(obj=st, tau=tau, c=cline, val=vline, nu=nu0, opt=opt)
  CALL GetSUPGParam(obj=st2, tau=tau2, c=cline, val=vline, nu=nu0, opt=opt)
  CALL OK(ALL(SHAPE(Get(tau2, Scalar, SpaceTime)) .EQ. [2, 2]), &
          "all time points, real nu: shape of tau")
  CALL OK(ALL(ABS(Get(tau2, Scalar, SpaceTime) - &
                  Get(tau, Scalar, SpaceTime)) &
              .LT. tol), "all time points, real nu: same tau")
END DO

CONTAINS

!> Space-time shape data of a linear line in space and in time
SUBROUTINE MakeST(elemsd, stelemsd)
  TYPE(ElemShapeData_), INTENT(IN) :: elemsd
  !! shape data of a linear line, used in space and in time
  TYPE(STElemShapeData_), ALLOCATABLE, INTENT(INOUT) :: stelemsd(:)
  !! space-time shape data, one per time point
  INTEGER(I4B) :: ii

  CALL Initiate(stelemsd, elemsd)
  DO ii = 1, SIZE(stelemsd)
    CALL ALLOCATE (stelemsd(ii), nsd=1, xidim=1, nns=2, nips=2, nnt=2)
    stelemsd(ii)%T = elemsd%N(:, ii)
    stelemsd(ii)%dTdTheta = elemsd%dNdXi(:, 1, ii)
    stelemsd(ii)%jt = 0.5_DFP
    stelemsd(ii)%wt = elemsd%ws(ii)
    stelemsd(ii)%N = elemsd%N
    stelemsd(ii)%dNdXi = elemsd%dNdXi
    stelemsd(ii)%ws = elemsd%ws
    CALL Set(obj=stelemsd(ii), val=xst, N=elemsd%N, T=stelemsd(ii)%T, &
             dNdXi=elemsd%dNdXi)
  END DO
END SUBROUTINE MakeST

!> Make the arrays larger than the stored data, and fill the spare
! entries with a junk value. The sizes nsd, xidim, nns, nips, nnt stay.
SUBROUTINE AddCapacity(obj)
  CLASS(ElemShapeData_), INTENT(INOUT) :: obj
  !! shape data
  REAL(DFP), ALLOCATABLE :: r1(:), r2(:, :), r3(:, :, :), r4(:, :, :, :)
  INTEGER(I4B) :: nns, nsd, xidim, nips, nnt

  nns = obj%nns
  nsd = obj%nsd
  xidim = obj%xidim
  nips = obj%nips

  ALLOCATE (r2(nns + 2, nips + 3))
  r2 = junk
  r2(1:nns, 1:nips) = obj%N
  CALL MOVE_ALLOC(r2, obj%N)

  ALLOCATE (r3(nns + 2, nsd + 1, nips + 3))
  r3 = junk
  r3(1:nns, 1:nsd, 1:nips) = obj%dNdXt
  CALL MOVE_ALLOC(r3, obj%dNdXt)

  ALLOCATE (r3(nsd + 1, xidim + 1, nips + 3))
  r3 = junk
  r3(1:nsd, 1:xidim, 1:nips) = obj%jacobian
  CALL MOVE_ALLOC(r3, obj%jacobian)

  SELECT TYPE (obj)
  TYPE IS (STElemShapeData_)
    nnt = obj%nnt

    ALLOCATE (r1(nnt + 1))
    r1 = junk
    r1(1:nnt) = obj%T
    CALL MOVE_ALLOC(r1, obj%T)

    ALLOCATE (r3(nns + 2, nnt + 1, nips + 3))
    r3 = junk
    r3(1:nns, 1:nnt, 1:nips) = obj%dNTdt
    CALL MOVE_ALLOC(r3, obj%dNTdt)

    ALLOCATE (r4(nns + 2, nnt + 1, nsd + 1, nips + 3))
    r4 = junk
    r4(1:nns, 1:nnt, 1:nsd, 1:nips) = obj%dNTdXt
    CALL MOVE_ALLOC(r4, obj%dNTdXt)
  END SELECT
END SUBROUTINE AddCapacity

END PROGRAM main
