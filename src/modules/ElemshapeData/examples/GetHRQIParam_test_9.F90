!> author: Vikas Sharma, Ph. D.
! date: 2026-12-26
! summary: GetHRQIParam when the arrays are larger than the stored data

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE BaseType, ONLY: STElemShapeData_
USE BaseType, ONLY: TypeElemNameOpt
USE ElemShapeData_Method, ONLY: ALLOCATE
USE ElemShapeData_Method, ONLY: GetHRQIParam
USE ElemShapeData_Method, ONLY: LagrangeElemShapeData
USE ElemShapeData_Method, ONLY: Set
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: QP_Initiate => Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: junk = 7.0_DFP
REAL(DFP), PARAMETER :: quadCoord(2, 4) = RESHAPE([-1.0_DFP, -1.0_DFP, &
                        1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP, &
                                                   1.0_DFP], [2, 4])
! rectangle [0, 2] x [0, 1], jacobian = diag(1, 1/2)
REAL(DFP), PARAMETER :: xcell(2, 4) = RESHAPE([0.0_DFP, 0.0_DFP, 2.0_DFP, &
                                               0.0_DFP, 2.0_DFP, 1.0_DFP, &
                                               0.0_DFP, 1.0_DFP], [2, 4])
TYPE(ElemShapeData_) :: cell
TYPE(STElemShapeData_) :: st(2)
TYPE(QuadraturePoint_) :: quad
INTEGER(I4B) :: ipt

CALL QP_Initiate(obj=quad, elemType=TypeElemNameOpt%quadrangle, &
                 domainName="BIUNIT", nips=[2], &
                 quadratureType=qpopt%GaussLegendre)
CALL LagrangeElemShapeData(obj=cell, quad=quad, nsd=2, xidim=2, &
                           elemType=TypeElemNameOpt%quadrangle, &
                           refelemCoord=quadCoord, domainName="BIUNIT", &
                           order=1)
CALL Set(obj=cell, val=xcell, N=cell%N, dNdXi=cell%dNdXi)

DO ipt = 1, 2
  CALL ALLOCATE (st(ipt), nsd=2, xidim=2, nns=4, nips=4, nnt=2)
  st(ipt)%T = 0.5_DFP
  st(ipt)%N = cell%N
  st(ipt)%dNdXt = cell%dNdXt
  st(ipt)%jacobian = cell%jacobian
  CALL AddCapacity(st(ipt))
END DO
CALL AddCapacity(cell)

! Test 1: space, level set p = y - 1/2, so r = (0, +-1) and h = 1
BLOCK
  REAL(DFP), ALLOCATABLE :: h(:), hmax(:), hmin(:), r(:, :)
  REAL(DFP) :: p(4)

  p = xcell(2, :) - 0.5_DFP
  CALL GetHRQIParam(obj=cell, h=h, val=NodalVariable(p, Scalar, Space), &
                    hmax=hmax, hmin=hmin, r=r)
  CALL OK(ALL(SHAPE(h) .EQ. [4]), "space: shape of h")
  CALL OK(ALL(SHAPE(r) .EQ. [2, 4]), "space: shape of r")
  CALL OK(ALL(ABS(h - 1.0_DFP) .LT. tol), "space: h = 1")
  CALL OK(ALL(ABS(hmax - 2.0_DFP) .LT. tol), "space: hmax = 2")
  CALL OK(ALL(ABS(hmin - 1.0_DFP) .LT. tol), "space: hmin = 1")
END BLOCK

! Test 2: space-time, level set p = y - 1/2, so r = (0, +-1) and h = 1
BLOCK
  REAL(DFP), ALLOCATABLE :: h(:, :), hmax(:, :), hmin(:, :), r(:, :, :)
  REAL(DFP) :: p(4)

  p = xcell(2, :) - 0.5_DFP
  CALL GetHRQIParam(obj=st, h=h, val=NodalVariable(p, Scalar, Space), &
                    hmax=hmax, hmin=hmin, r=r)
  CALL OK(ALL(SHAPE(h) .EQ. [4, 2]), "space-time: shape of h")
  CALL OK(ALL(SHAPE(r) .EQ. [2, 4, 2]), "space-time: shape of r")
  CALL OK(ALL(ABS(h - 1.0_DFP) .LT. tol), "space-time: h = 1")
  CALL OK(ALL(ABS(hmax - 2.0_DFP) .LT. tol), "space-time: hmax = 2")
  CALL OK(ALL(ABS(hmin - 1.0_DFP) .LT. tol), "space-time: hmin = 1")
END BLOCK

CONTAINS

!> Make the arrays larger than the stored data, and fill the spare
! entries with a junk value. The sizes nsd, xidim, nns and nips stay.
SUBROUTINE AddCapacity(obj)
  CLASS(ElemShapeData_), INTENT(INOUT) :: obj
  !! shape data
  REAL(DFP), ALLOCATABLE :: r2(:, :), r3(:, :, :)

  ALLOCATE (r2(obj%nns + 2, obj%nips + 3))
  r2 = junk
  r2(1:obj%nns, 1:obj%nips) = obj%N
  CALL MOVE_ALLOC(r2, obj%N)

  ALLOCATE (r3(obj%nns + 2, obj%nsd + 1, obj%nips + 3))
  r3 = junk
  r3(1:obj%nns, 1:obj%nsd, 1:obj%nips) = obj%dNdXt
  CALL MOVE_ALLOC(r3, obj%dNdXt)

  ALLOCATE (r3(obj%nsd + 1, obj%xidim + 1, obj%nips + 3))
  r3 = junk
  r3(1:obj%nsd, 1:obj%xidim, 1:obj%nips) = obj%jacobian
  CALL MOVE_ALLOC(r3, obj%jacobian)
END SUBROUTINE AddCapacity

END PROGRAM main
