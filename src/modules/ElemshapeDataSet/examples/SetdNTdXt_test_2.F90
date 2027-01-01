!> author: Vikas Sharma, Ph. D.
! date: 2026-12-27
! summary: SetdNTdXt and SetdNTdt with arrays larger than the stored data

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: STElemShapeData_
USE BaseType, ONLY: TypeElemNameOpt
USE ElemShapeData_Method, ONLY: ALLOCATE
USE ElemShapeData_Method, ONLY: LagrangeElemShapeData
USE ElemShapeData_Method, ONLY: Set
USE ElemShapeData_Method, ONLY: SetdNTdt
USE ElemShapeData_Method, ONLY: SetdNTdXt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: QP_Initiate => Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: junk = 7.0_DFP
REAL(DFP), PARAMETER :: lineCoord(1, 2) = RESHAPE([-1.0_DFP, 1.0_DFP], &
                                                  [1, 2])
REAL(DFP), PARAMETER :: xst(1, 2, 2) = RESHAPE([0.0_DFP, 2.0_DFP, 0.0_DFP, &
                                                4.0_DFP], [1, 2, 2])
! st: arrays of exact size; st2: the same data in larger arrays
TYPE(STElemShapeData_) :: st, st2
INTEGER(I4B) :: s(4)

CALL MakeST(st)
CALL Set(obj=st, val=xst, N=st%N, T=st%T, dNdXi=st%dNdXi)
st2 = st
CALL AddCapacity(st2)
s = SHAPE(st2%dNTdXt)

! Test 1: SetdNTdXt keeps the larger array and sets the stored part.
! The length at the time point is 3.5, so dN/dx = [-1, 1] / 3.5
st2%dNTdXt = junk
CALL SetdNTdXt(obj=st2)
CALL OK(ALL(SHAPE(st2%dNTdXt) .EQ. s), "dNTdXt: capacity is kept")
CALL OK(ALL(ABS(st2%dNTdXt(1:2, 1:2, 1:1, 1:2) - st%dNTdXt) .LT. tol), &
        "dNTdXt: same values")
CALL OK(ABS(st2%dNTdXt(2, 2, 1, 1) - 0.75_DFP / 3.5_DFP) .LT. tol, &
        "dNTdXt = T dN/dx")

! Test 2: SetdNTdt on a moving mesh, also with a larger val
BLOCK
  REAL(DFP) :: val(2, 3, 2)

  val = junk
  val(1:1, 1:2, :) = xst
  st2%dNTdt = junk
  CALL SetdNTdt(obj=st2, val=val)
  CALL OK(ALL(ABS(st2%dNTdt(1:2, 1:2, 1:2) - st%dNTdt) .LT. tol), &
          "dNTdt: same values")
END BLOCK

CONTAINS

!> Space-time shape data of a linear line at one time point, on the space
! element that grows from [0, 2] to [0, 4]
SUBROUTINE MakeST(obj)
  TYPE(STElemShapeData_), INTENT(INOUT) :: obj
  !! space-time shape data
  TYPE(ElemShapeData_) :: line
  TYPE(QuadraturePoint_) :: quad

  CALL QP_Initiate(obj=quad, elemType=TypeElemNameOpt%line, &
                   domainName="BIUNIT", nips=[2], &
                   quadratureType=qpopt%GaussLegendre)
  CALL LagrangeElemShapeData(obj=line, quad=quad, nsd=1, xidim=1, &
                             elemType=TypeElemNameOpt%line, &
                             refelemCoord=lineCoord, domainName="BIUNIT", &
                             order=1)
  CALL ALLOCATE (obj, nsd=1, xidim=1, nns=2, nips=2, nnt=2)
  obj%T = [0.25_DFP, 0.75_DFP]
  obj%dTdTheta = [-0.5_DFP, 0.5_DFP]
  obj%jt = 0.5_DFP
  obj%wt = 1.0_DFP
  obj%ws = line%ws
  obj%N = line%N
  obj%dNdXi = line%dNdXi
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

  ALLOCATE (r2(nns + 2, nips + 3))
  r2 = junk
  r2(1:nns, 1:nips) = obj%NLaplacian
  CALL MOVE_ALLOC(r2, obj%NLaplacian)

  ALLOCATE (r3(nns + 2, xidim + 1, nips + 3))
  r3 = junk
  r3(1:nns, 1:xidim, 1:nips) = obj%dNdXi
  CALL MOVE_ALLOC(r3, obj%dNdXi)

  ALLOCATE (r2(nsd + 1, nips + 3))
  r2 = junk
  r2(1:nsd, 1:nips) = obj%coord
  CALL MOVE_ALLOC(r2, obj%coord)

  ALLOCATE (r2(4, nips + 3))
  r2 = junk
  r2(1:3, 1:nips) = obj%normal
  CALL MOVE_ALLOC(r2, obj%normal)

  ALLOCATE (r1(nips + 3))
  r1 = junk
  r1(1:nips) = obj%js
  CALL MOVE_ALLOC(r1, obj%js)

  ALLOCATE (r1(nips + 3))
  r1 = junk
  r1(1:nips) = obj%ws
  CALL MOVE_ALLOC(r1, obj%ws)

  ALLOCATE (r1(nips + 3))
  r1 = junk
  r1(1:nips) = obj%thickness
  CALL MOVE_ALLOC(r1, obj%thickness)

  SELECT TYPE (obj)
  TYPE IS (STElemShapeData_)
    nnt = obj%nnt

    ALLOCATE (r1(nnt + 1))
    r1 = junk
    r1(1:nnt) = obj%T
    CALL MOVE_ALLOC(r1, obj%T)

    ALLOCATE (r1(nnt + 1))
    r1 = junk
    r1(1:nnt) = obj%dTdTheta
    CALL MOVE_ALLOC(r1, obj%dTdTheta)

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
