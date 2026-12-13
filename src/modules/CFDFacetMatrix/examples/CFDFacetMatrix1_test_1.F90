!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: CFDFacetMatrix1, jump of the viscous traction across a facet
!
! Two linear triangles share the edge y = 0, x in [0, 1].
! The master cell (0,0), (1,0), (0,1) lies above it, normal (0, -1).
! The slave cell (1,0), (0,0), (0,-1) lies below it, normal (0, 1).
! The shape data is set by hand at two points of the edge.
! The slave lists its points in the opposite order, so
! quadMap = [2, 1].
! A velocity vector holds the x components of the 3 master and
! 3 slave nodes, then the y components.
! CFDFacetMatrix1 gives u^T K u = int |[[(grad u + grad u^T) n]]|^2 dS.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE ElemShapeData_Method, ONLY: Initiate
USE CFDFacetMatrix_Method, ONLY: CFDFacetMatrix1
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: quadMap(2) = [2, 1]
! rigid rotation u = (-y, x): no strain
REAL(DFP), PARAMETER :: rotation(12) = [0.0_DFP, 0.0_DFP, -1.0_DFP, &
                                        0.0_DFP, 0.0_DFP, 1.0_DFP, &
                                        0.0_DFP, 1.0_DFP, 0.0_DFP, &
                                        1.0_DFP, 0.0_DFP, 0.0_DFP]
! shear u = (y, 0): traction is continuous
REAL(DFP), PARAMETER :: shear(12) = [0.0_DFP, 0.0_DFP, 1.0_DFP, &
                                     0.0_DFP, 0.0_DFP, -1.0_DFP, &
                                     0.0_DFP, 0.0_DFP, 0.0_DFP, &
                                     0.0_DFP, 0.0_DFP, 0.0_DFP]
! kink u = (|y|, 0): traction jump (-2, 0)
REAL(DFP), PARAMETER :: kink(12) = [0.0_DFP, 0.0_DFP, 1.0_DFP, &
                                    0.0_DFP, 0.0_DFP, 1.0_DFP, &
                                    0.0_DFP, 0.0_DFP, 0.0_DFP, &
                                    0.0_DFP, 0.0_DFP, 0.0_DFP]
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

  ans = CFDFacetMatrix1(masterElemSD=master, slaveElemSD=slave, &
                     quadMap=quadMap)
  CALL OK(SIZE(ans, 1) .EQ. 12 .AND. SIZE(ans, 2) .EQ. 12, &
          "CFDFacetMatrix1_1: shape (nsd (nns1 + nns2), same)")
  CALL OK(ALL(ABS(MATMUL(ans, rotation)) .LT. tol), &
          "CFDFacetMatrix1_1: rigid rotation gives zero")
  CALL OK(ALL(ABS(MATMUL(ans, shear)) .LT. tol), &
          "CFDFacetMatrix1_1: continuous traction gives zero")
  CALL OK(ABS(DOT_PRODUCT(kink, MATMUL(ans, kink)) - 4.0_DFP) .LT. tol, &
          "CFDFacetMatrix1_1: kink gives 4")
END BLOCK

! Test 2: real mu
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix1(masterElemSD=master, slaveElemSD=slave, &
                     muMaster=2.0_DFP, muSlave=2.0_DFP, quadMap=quadMap)
  CALL OK(ABS(DOT_PRODUCT(kink, MATMUL(ans, kink)) - 16.0_DFP) &
          .LT. tol, "CFDFacetMatrix1_2: mu = 2 gives 16")
END BLOCK

! Test 3: real mu and tau at the master points
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ! 4 * (0.25 * 1 + 0.75 * 2) = 7
  ans = CFDFacetMatrix1(masterElemSD=master, slaveElemSD=slave, &
                     muMaster=1.0_DFP, muSlave=1.0_DFP, &
                     tauvar=QuadratureVariable([1.0_DFP, 2.0_DFP], &
                                               Scalar, Space), &
                     quadMap=quadMap)
  CALL OK(ABS(DOT_PRODUCT(kink, MATMUL(ans, kink)) - 7.0_DFP) &
          .LT. tol, "CFDFacetMatrix1_3: tau = (1, 2) gives 7")
END BLOCK

! Test 4: mu as a FEVariable, slave values read through quadMap
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ! jump (-3, 0) at master point 1, (-2, 0) at master point 2
  ! 0.25 * 9 + 0.75 * 4 = 5.25
  ans = CFDFacetMatrix1(masterElemSD=master, slaveElemSD=slave, &
                     muMaster=muOne, muSlave=muSlave, quadMap=quadMap)
  CALL OK(ABS(DOT_PRODUCT(kink, MATMUL(ans, kink)) - 5.25_DFP) &
          .LT. tol, "CFDFacetMatrix1_4: mu read through quadMap")

  ans = CFDFacetMatrix1(masterElemSD=master, slaveElemSD=slave, &
                     muMaster=muOne, muSlave=muSlave, &
                     tauvar=NodalVariable(2.0_DFP, Scalar, Constant), &
                     quadMap=quadMap)
  CALL OK(ABS(DOT_PRODUCT(kink, MATMUL(ans, kink)) - 10.5_DFP) &
          .LT. tol, "CFDFacetMatrix1_5: tau = 2 doubles the value")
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
