!> author: Vikas Sharma, Ph. D.
! date: 2026-12-27
! summary: HRGN element length when the arrays are larger than the stored data

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE BaseType, ONLY: STElemShapeData_
USE BaseType, ONLY: TypeElemNameOpt
USE ElemShapeData_Method, ONLY: ALLOCATE
USE ElemShapeData_Method, ONLY: GetHRGNParam
USE ElemShapeData_Method, ONLY: Initiate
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

! Test 1: space cell, level set y - 1/2, so h = 1 (the cell height)
BLOCK
  REAL(DFP), ALLOCATABLE :: h(:)

  CALL GetHRGNParam(obj=cell2, h=h, val=NodalVariable(pcell, Scalar, Space))
  CALL OK(SIZE(h) .EQ. 4, "space: h(nips)")
  CALL OK(ALL(ABS(h - 1.0_DFP) .LT. tol), "space: h = 1")
END BLOCK

! Test 2: a matrix val has no direction, so h = hmin = 1
BLOCK
  REAL(DFP), ALLOCATABLE :: h(:)
  REAL(DFP) :: m(2, 2, 4)

  m = 1.0_DFP
  CALL GetHRGNParam(obj=cell2, h=h, val=NodalVariable(m, Matrix, Space))
  CALL OK(SIZE(h) .EQ. 4, "matrix: h(nips)")
  CALL OK(ALL(ABS(h - 1.0_DFP) .LT. tol), "matrix: h = hmin = 1")
END BLOCK

! Test 3: one time point, same h as with arrays of exact size
BLOCK
  REAL(DFP), ALLOCATABLE :: h(:), h2(:)

  CALL GetHRGNParam(obj=st(1), h=h, val=NodalVariable(pline, Scalar, Space))
  CALL GetHRGNParam(obj=st2(1), h=h2, &
                    val=NodalVariable(pline, Scalar, Space))
  CALL OK(SIZE(h2) .EQ. 2, "one time point: h(nips)")
  CALL OK(ALL(ABS(h2 - h) .LT. tol), "one time point: same h")
END BLOCK

! Test 4: all time points, same h as with arrays of exact size
BLOCK
  REAL(DFP), ALLOCATABLE :: h(:, :), h2(:, :)

  CALL GetHRGNParam(obj=st, h=h, val=NodalVariable(pline, Scalar, Space))
  CALL GetHRGNParam(obj=st2, h=h2, val=NodalVariable(pline, Scalar, Space))
  CALL OK(ALL(SHAPE(h2) .EQ. [2, 2]), "all time points: h(nips, nipt)")
  CALL OK(ALL(ABS(h2 - h) .LT. tol), "all time points: same h")
END BLOCK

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
