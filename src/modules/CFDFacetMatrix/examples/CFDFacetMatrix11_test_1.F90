!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: CFDFacetMatrix11, jump of the normal derivative across a facet
!
! Two linear triangles share the edge y = 0, x in [0, 1].
! The master cell (0,0), (1,0), (0,1) lies above it, normal (0, -1).
! The slave cell (1,0), (0,0), (0,-1) lies below it, normal (0, 1).
! The shape data is set by hand at two points of the edge.
! The slave lists its points in the opposite order, so
! quadMap = [2, 1].
! The degrees of freedom are the 3 master nodes, then the 3 slave nodes.
! A smooth u = y has no jump, so K u = 0.
! A kink u = |y| has jump -2, so u^T K u = 4.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE ElemShapeData_Method, ONLY: Initiate
USE CFDFacetMatrix_Method, ONLY: CFDFacetMatrix11
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: quadMap(2) = [2, 1]
! u = y (smooth) and u = |y| (kink) at master then slave nodes
REAL(DFP), PARAMETER :: smooth(6) = [0.0_DFP, 0.0_DFP, 1.0_DFP, &
                                     0.0_DFP, 0.0_DFP, -1.0_DFP]
REAL(DFP), PARAMETER :: kink(6) = [0.0_DFP, 0.0_DFP, 1.0_DFP, &
                                   0.0_DFP, 0.0_DFP, 1.0_DFP]
TYPE(ElemShapeData_) :: master, slave
TYPE(FEVariable_) :: muOne, muSlave

CALL MakeMaster(master)
CALL MakeSlave(slave)
muOne = NodalVariable(1.0_DFP, Scalar, Constant)
! mu at the slave points: 1 at x = 0.75, 2 at x = 0.25
muSlave = QuadratureVariable([1.0_DFP, 2.0_DFP], Scalar, Space)

! Test 1: no coefficient
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix11(masterElemSD=master, slaveElemSD=slave, &
                      quadMap=quadMap)
  CALL OK(SIZE(ans, 1) .EQ. 6 .AND. SIZE(ans, 2) .EQ. 6, &
          "CFDFacetMatrix11_1: shape (nns1 + nns2, nns1 + nns2)")
  CALL OK(ALL(ABS(MATMUL(ans, smooth)) .LT. tol), &
          "CFDFacetMatrix11_1: smooth u has no jump")
  CALL OK(ABS(DOT_PRODUCT(kink, MATMUL(ans, kink)) - 4.0_DFP) .LT. tol, &
          "CFDFacetMatrix11_1: kink u gives 4")
END BLOCK

! Test 2: nCopy repeats the matrix on the diagonal
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :), ans1(:, :)

  ans1 = CFDFacetMatrix11(masterElemSD=master, slaveElemSD=slave, &
                       quadMap=quadMap)
  ans = CFDFacetMatrix11(masterElemSD=master, slaveElemSD=slave, &
                      quadMap=quadMap, nCopy=2)
  CALL OK(SIZE(ans, 1) .EQ. 12, "nCopy = 2: 12 rows")
  CALL OK(ALL(ABS(ans(7:12, 7:12) - ans1) .LT. tol), &
          "nCopy = 2: second diagonal block")
END BLOCK

! Test 3: real mu on each side
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix11(masterElemSD=master, slaveElemSD=slave, &
                      muMaster=2.0_DFP, muSlave=2.0_DFP, quadMap=quadMap)
  CALL OK(ABS(DOT_PRODUCT(kink, MATMUL(ans, kink)) - 16.0_DFP) &
          .LT. tol, "CFDFacetMatrix11_2: mu = 2 gives 16")

  ! tau = 1, 2 at the master points: 4 * (0.25 + 0.75 * 2) = 7
  ans = CFDFacetMatrix11(masterElemSD=master, slaveElemSD=slave, &
                      muMaster=1.0_DFP, muSlave=1.0_DFP, &
                      tauvar=QuadratureVariable([1.0_DFP, 2.0_DFP], &
                                                Scalar, Space), &
                      quadMap=quadMap)
  CALL OK(ABS(DOT_PRODUCT(kink, MATMUL(ans, kink)) - 7.0_DFP) &
          .LT. tol, "CFDFacetMatrix11_3: tau = (1, 2) gives 7")
END BLOCK

! Test 4: mu as a FEVariable, slave values read through quadMap
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ! master point 1 meets slave mu = 2: jump -3
  ! master point 2 meets slave mu = 1: jump -2
  ! 0.25 * 9 + 0.75 * 4 = 5.25
  ans = CFDFacetMatrix11(masterElemSD=master, slaveElemSD=slave, &
                      muMaster=muOne, muSlave=muSlave, quadMap=quadMap)
  CALL OK(ABS(DOT_PRODUCT(kink, MATMUL(ans, kink)) - 5.25_DFP) &
          .LT. tol, "CFDFacetMatrix11_4: mu read through quadMap")

  ans = CFDFacetMatrix11(masterElemSD=master, slaveElemSD=slave, &
                      muMaster=muOne, muSlave=muSlave, &
                      tauvar=NodalVariable(1.0_DFP, Scalar, Constant), &
                      quadMap=quadMap)
  CALL OK(ABS(DOT_PRODUCT(kink, MATMUL(ans, kink)) - 5.25_DFP) &
          .LT. tol, "CFDFacetMatrix11_5: tau = 1 gives the same value")
END BLOCK

CONTAINS

!> Master cell: linear triangle (0,0), (1,0), (0,1), data at the
! points x = 0.25, 0.75 of the edge y = 0, weights 0.25, 0.75
SUBROUTINE MakeMaster(obj)
  TYPE(ElemShapeData_), INTENT(INOUT) :: obj
  !! shape data of the master cell
  INTEGER(I4B) :: ips

  CALL Initiate(obj=obj, nsd=2, xidim=2, nns=3, nips=2)
  obj%N(:, 1) = [0.75_DFP, 0.25_DFP, 0.0_DFP]
  obj%N(:, 2) = [0.25_DFP, 0.75_DFP, 0.0_DFP]
  obj%ws = [0.25_DFP, 0.75_DFP]
  obj%js = 1.0_DFP
  obj%thickness = 1.0_DFP
  DO ips = 1, 2
    obj%dNdXt(:, 1, ips) = [-1.0_DFP, 1.0_DFP, 0.0_DFP]
    obj%dNdXt(:, 2, ips) = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
    obj%normal(:, ips) = [0.0_DFP, -1.0_DFP, 0.0_DFP]
  END DO
END SUBROUTINE MakeMaster

!> Slave cell: linear triangle (1,0), (0,0), (0,-1), data at the
! points x = 0.75, 0.25 of the edge y = 0 (reverse order)
SUBROUTINE MakeSlave(obj)
  TYPE(ElemShapeData_), INTENT(INOUT) :: obj
  !! shape data of the slave cell
  INTEGER(I4B) :: ips

  CALL Initiate(obj=obj, nsd=2, xidim=2, nns=3, nips=2)
  obj%N(:, 1) = [0.75_DFP, 0.25_DFP, 0.0_DFP]
  obj%N(:, 2) = [0.25_DFP, 0.75_DFP, 0.0_DFP]
  obj%ws = [0.75_DFP, 0.25_DFP]
  obj%js = 1.0_DFP
  obj%thickness = 1.0_DFP
  DO ips = 1, 2
    obj%dNdXt(:, 1, ips) = [1.0_DFP, -1.0_DFP, 0.0_DFP]
    obj%dNdXt(:, 2, ips) = [0.0_DFP, 1.0_DFP, -1.0_DFP]
    obj%normal(:, ips) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
  END DO
END SUBROUTINE MakeSlave

END PROGRAM main
