!> author: Vikas Sharma, Ph. D.
! date: 2026-12-27
! summary: Local gradient when the arrays are larger than the stored data

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: STElemShapeData_
USE BaseType, ONLY: TypeElemNameOpt
USE ElemShapeData_Method, ONLY: ALLOCATE
USE ElemShapeData_Method, ONLY: GetLocalGradient
USE ElemShapeData_Method, ONLY: LagrangeElemShapeData
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: QP_Initiate => Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: junk = 7.0_DFP
REAL(DFP), PARAMETER :: lineCoord(1, 2) = RESHAPE([-1.0_DFP, 1.0_DFP], &
                                                  [1, 2])
REAL(DFP), PARAMETER :: quadCoord(2, 4) = RESHAPE([-1.0_DFP, -1.0_DFP, &
                        1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP, &
                                                   1.0_DFP], [2, 4])
! nodal values on the rectangle [0, 2] x [0, 1], x = 1 + xi,
! y = (1 + eta) / 2: u = x + 3 y and w = 2 x + 4 y
REAL(DFP), PARAMETER :: u(4) = [0.0_DFP, 2.0_DFP, 5.0_DFP, 3.0_DFP]
REAL(DFP), PARAMETER :: w(4) = [0.0_DFP, 4.0_DFP, 8.0_DFP, 4.0_DFP]
! space-time values on the line [0, 2]: c(a) x at time node a, c = [1, 3]
REAL(DFP), PARAMETER :: ust(2, 2) = RESHAPE([0.0_DFP, 2.0_DFP, &
                                             0.0_DFP, 6.0_DFP], [2, 2])
! time shape functions at the time point, so d(ust)/dxi = c
REAL(DFP), PARAMETER :: timeShape(2) = [0.25_DFP, 0.75_DFP]
REAL(DFP), PARAMETER :: c = 2.5_DFP
TYPE(ElemShapeData_) :: cell, line
TYPE(STElemShapeData_) :: st
TYPE(QuadraturePoint_) :: quad, lineQuad

CALL QP_Initiate(obj=quad, elemType=TypeElemNameOpt%quadrangle, &
                 domainName="BIUNIT", nips=[2], &
                 quadratureType=qpopt%GaussLegendre)
CALL LagrangeElemShapeData(obj=cell, quad=quad, nsd=2, xidim=2, &
                           elemType=TypeElemNameOpt%quadrangle, &
                           refelemCoord=quadCoord, domainName="BIUNIT", &
                           order=1)
CALL AddCapacity(cell)

CALL QP_Initiate(obj=lineQuad, elemType=TypeElemNameOpt%line, &
                 domainName="BIUNIT", nips=[2], &
                 quadratureType=qpopt%GaussLegendre)
CALL LagrangeElemShapeData(obj=line, quad=lineQuad, nsd=1, xidim=1, &
                           elemType=TypeElemNameOpt%line, &
                           refelemCoord=lineCoord, domainName="BIUNIT", &
                           order=1)
CALL ALLOCATE (st, nsd=1, xidim=1, nns=2, nips=2, nnt=2)
st%N = line%N
st%dNdXi = line%dNdXi
st%T = timeShape
CALL AddCapacity(st)

! Test 1: space scalar u, du/dxi = 1, du/deta = 3/2
BLOCK
  REAL(DFP), ALLOCATABLE :: lg(:, :)

  CALL GetLocalGradient(obj=cell, lg=lg, val=u)
  CALL OK(ALL(SHAPE(lg) .EQ. [2, 4]), "scalar: shape of lg")
  CALL OK(ALL(ABS(lg(1, :) - 1.0_DFP) .LT. tol), "scalar: du/dxi = 1")
  CALL OK(ALL(ABS(lg(2, :) - 1.5_DFP) .LT. tol), "scalar: du/deta = 3/2")
END BLOCK

! Test 2: space vector (u, w)
BLOCK
  REAL(DFP), ALLOCATABLE :: lg(:, :, :)
  REAL(DFP) :: v(2, 4)

  v(1, :) = u
  v(2, :) = w
  CALL GetLocalGradient(obj=cell, lg=lg, val=v)
  CALL OK(ALL(SHAPE(lg) .EQ. [2, 2, 4]), "vector: shape of lg")
  CALL OK(ALL(ABS(lg(1, 1, :) - 1.0_DFP) .LT. tol), "vector: du/dxi = 1")
  CALL OK(ALL(ABS(lg(1, 2, :) - 1.5_DFP) .LT. tol), "vector: du/deta = 3/2")
  CALL OK(ALL(ABS(lg(2, :, :) - 2.0_DFP) .LT. tol), &
          "vector: dw/dxi = dw/deta = 2")
END BLOCK

! Test 3: space matrix with rows (u) and (w)
BLOCK
  REAL(DFP), ALLOCATABLE :: lg(:, :, :, :)
  REAL(DFP) :: m(2, 1, 4)

  m(1, 1, :) = u
  m(2, 1, :) = w
  CALL GetLocalGradient(obj=cell, lg=lg, val=m)
  CALL OK(ALL(SHAPE(lg) .EQ. [2, 1, 2, 4]), "matrix: shape of lg")
  CALL OK(ALL(ABS(lg(1, 1, 1, :) - 1.0_DFP) .LT. tol), "matrix: du/dxi = 1")
  CALL OK(ALL(ABS(lg(1, 1, 2, :) - 1.5_DFP) .LT. tol), &
          "matrix: du/deta = 3/2")
  CALL OK(ALL(ABS(lg(2, 1, :, :) - 2.0_DFP) .LT. tol), &
          "matrix: dw/dxi = dw/deta = 2")
END BLOCK

! Test 4: space-time scalar
BLOCK
  REAL(DFP), ALLOCATABLE :: lg(:, :)

  CALL GetLocalGradient(obj=st, lg=lg, val=ust)
  CALL OK(ALL(SHAPE(lg) .EQ. [1, 2]), "st scalar: shape of lg")
  CALL OK(ALL(ABS(lg - c) .LT. tol), "st scalar: T1 c1 + T2 c2")
END BLOCK

! Test 5: space-time vector (ust, 2 ust)
BLOCK
  REAL(DFP), ALLOCATABLE :: lg(:, :, :)
  REAL(DFP) :: v(2, 2, 2)

  v(1, :, :) = ust
  v(2, :, :) = 2.0_DFP * ust
  CALL GetLocalGradient(obj=st, lg=lg, val=v)
  CALL OK(ALL(SHAPE(lg) .EQ. [2, 1, 2]), "st vector: shape of lg")
  CALL OK(ALL(ABS(lg(1, :, :) - c) .LT. tol), "st vector: row 1")
  CALL OK(ALL(ABS(lg(2, :, :) - 2.0_DFP * c) .LT. tol), "st vector: row 2")
END BLOCK

! Test 6: space-time matrix with rows (ust) and (2 ust)
BLOCK
  REAL(DFP), ALLOCATABLE :: lg(:, :, :, :)
  REAL(DFP) :: m(2, 1, 2, 2)

  m(1, 1, :, :) = ust
  m(2, 1, :, :) = 2.0_DFP * ust
  CALL GetLocalGradient(obj=st, lg=lg, val=m)
  CALL OK(ALL(SHAPE(lg) .EQ. [2, 1, 1, 2]), "st matrix: shape of lg")
  CALL OK(ALL(ABS(lg(1, :, :, :) - c) .LT. tol), "st matrix: row 1")
  CALL OK(ALL(ABS(lg(2, :, :, :) - 2.0_DFP * c) .LT. tol), "st matrix: row 2")
END BLOCK

CONTAINS

!> Make N, dNdXi and T larger than the stored data, and fill the spare
! entries with a junk value. The sizes xidim, nns, nips, nnt stay.
SUBROUTINE AddCapacity(obj)
  CLASS(ElemShapeData_), INTENT(INOUT) :: obj
  !! shape data
  REAL(DFP), ALLOCATABLE :: r1(:), r2(:, :), r3(:, :, :)
  INTEGER(I4B) :: nns, xidim, nips, nnt

  nns = obj%nns
  xidim = obj%xidim
  nips = obj%nips

  ALLOCATE (r2(nns + 2, nips + 3))
  r2 = junk
  r2(1:nns, 1:nips) = obj%N
  CALL MOVE_ALLOC(r2, obj%N)

  ALLOCATE (r3(nns + 2, xidim + 1, nips + 3))
  r3 = junk
  r3(1:nns, 1:xidim, 1:nips) = obj%dNdXi
  CALL MOVE_ALLOC(r3, obj%dNdXi)

  SELECT TYPE (obj)
  TYPE IS (STElemShapeData_)
    nnt = obj%nnt
    ALLOCATE (r1(nnt + 1))
    r1 = junk
    r1(1:nnt) = obj%T
    CALL MOVE_ALLOC(r1, obj%T)
  END SELECT
END SUBROUTINE AddCapacity

END PROGRAM main
