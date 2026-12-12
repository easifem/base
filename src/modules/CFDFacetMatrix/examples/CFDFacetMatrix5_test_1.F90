!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: CFDFacetMatrix5, jump of the viscous traction against a gradient
!
! Two linear triangles share the edge y = 0, x in [0, 1].
! The master cell (0,0), (1,0), (0,1) lies above it, normal (0, -1).
! The slave cell (1,0), (0,0), (0,-1) lies below it, normal (0, 1).
! The shape data is set by hand at two points of the edge.
! The slave lists its points in the opposite order, so
! quadMap = [2, 1].
! A velocity vector holds the x components of the 3 master and
! 3 slave nodes, then the y components.
! With opt = 1, the rows are these velocity DOFs and the columns are
! the 6 nodes. A velocity u contracted with the rows gives
! int 0.5 tau [[mu (grad u + grad u^T) n]] . grad N^J dS.
! For u = (0, |y|) the jump is (0, -4), so the result is -2 dN^J / dy.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE ElemShapeData_Method, ONLY: Initiate
USE CFDFacetMatrix_Method, ONLY: CFDFacetMatrix5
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
! kink u = (0, |y|): traction jump (0, -4)
REAL(DFP), PARAMETER :: kink(12) = [0.0_DFP, 0.0_DFP, 0.0_DFP, &
                                    0.0_DFP, 0.0_DFP, 0.0_DFP, &
                                    0.0_DFP, 0.0_DFP, 1.0_DFP, &
                                    0.0_DFP, 0.0_DFP, 1.0_DFP]
! -2 dN^J / dy at master then slave nodes
REAL(DFP), PARAMETER :: r(6) = [2.0_DFP, 0.0_DFP, -2.0_DFP, &
                                0.0_DFP, -2.0_DFP, 2.0_DFP]
TYPE(ElemShapeData_) :: master, slave
TYPE(FEVariable_) :: muOne, muSlave, two

CALL MakeMaster(master)
CALL MakeSlave(slave)
muOne = NodalVariable(1.0_DFP, Scalar, Constant)
two = NodalVariable(2.0_DFP, Scalar, Constant)
! mu at the slave points: 1 at x = 0.75, 2 at x = 0.25
muSlave = QuadratureVariable([1.0_DFP, 2.0_DFP], Scalar, Space)

! Test 1: no coefficient, opt = 1
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix5(masterElemSD=master, slaveElemSD=slave, &
                     quadMap=quadMap, opt=1)
  CALL OK(SIZE(ans, 1) .EQ. 12 .AND. SIZE(ans, 2) .EQ. 6, &
          "CFDFacetMatrix5_1: opt = 1, shape (nsd nns, nns)")
  CALL OK(ALL(ABS(MATMUL(rotation, ans)) .LT. tol), &
          "CFDFacetMatrix5_1: rigid rotation gives zero")
  CALL OK(ALL(ABS(MATMUL(kink, ans) - r) .LT. tol), &
          "CFDFacetMatrix5_1: kink gives -2 dN/dy")
END BLOCK

! Test 2: opt = 2 moves the component index to the columns
BLOCK
  REAL(DFP), ALLOCATABLE :: ans1(:, :), ans2(:, :)
  INTEGER(I4B) :: jj

  ans1 = CFDFacetMatrix5(masterElemSD=master, slaveElemSD=slave, &
                      quadMap=quadMap, opt=1)
  ans2 = CFDFacetMatrix5(masterElemSD=master, slaveElemSD=slave, &
                      quadMap=quadMap, opt=2)
  CALL OK(SIZE(ans2, 1) .EQ. 6 .AND. SIZE(ans2, 2) .EQ. 12, &
          "CFDFacetMatrix5_1: opt = 2, shape (nns, nsd nns)")
  DO jj = 1, 2
    CALL OK(ALL(ABS(ans2(:, 6 * jj - 5:6 * jj) &
                    - ans1(6 * jj - 5:6 * jj, :)) .LT. tol), &
            "CFDFacetMatrix5_1: opt = 2 block jj = opt = 1 block jj")
  END DO
END BLOCK

! Test 3: real mu scales the whole traction
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix5(masterElemSD=master, slaveElemSD=slave, &
                     muMaster=2.0_DFP, muSlave=2.0_DFP, &
                     quadMap=quadMap, opt=1)
  CALL OK(ALL(ABS(MATMUL(kink, ans) - 2.0_DFP * r) .LT. tol), &
          "CFDFacetMatrix5_2: mu = 2 doubles the result")

  ans = CFDFacetMatrix5(masterElemSD=master, slaveElemSD=slave, &
                     muMaster=1.0_DFP, muSlave=1.0_DFP, &
                     tauMaster=2.0_DFP, tauSlave=2.0_DFP, &
                     quadMap=quadMap, opt=1)
  CALL OK(ALL(ABS(MATMUL(kink, ans) - 2.0_DFP * r) .LT. tol), &
          "CFDFacetMatrix5_3: tau = 2 doubles the result")
END BLOCK

! Test 4: mu as a FEVariable, slave values read through quadMap
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ! jump (0, -6) at master point 1, (0, -4) at master point 2
  ! 0.25 * (-6) + 0.75 * (-4) = -4.5 = 1.125 * (-4)
  ans = CFDFacetMatrix5(masterElemSD=master, slaveElemSD=slave, &
                     muMaster=muOne, muSlave=muSlave, &
                     quadMap=quadMap, opt=1)
  CALL OK(ALL(ABS(MATMUL(kink, ans) - 1.125_DFP * r) .LT. tol), &
          "CFDFacetMatrix5_4: mu read through quadMap")

  ans = CFDFacetMatrix5(masterElemSD=master, slaveElemSD=slave, &
                     muMaster=muOne, muSlave=muSlave, &
                     tauMaster=muOne, tauSlave=muOne, &
                     quadMap=quadMap, opt=1)
  CALL OK(ALL(ABS(MATMUL(kink, ans) - 1.125_DFP * r) .LT. tol), &
          "CFDFacetMatrix5_6: mu read through quadMap")
END BLOCK

! Test 5: real mu, tau as a FEVariable
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix5(masterElemSD=master, slaveElemSD=slave, &
                     muMaster=1.0_DFP, muSlave=1.0_DFP, &
                     tauMaster=two, tauSlave=two, &
                     quadMap=quadMap, opt=1)
  CALL OK(ALL(ABS(MATMUL(kink, ans) - 2.0_DFP * r) .LT. tol), &
          "CFDFacetMatrix5_5: tau = 2 doubles the result")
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
