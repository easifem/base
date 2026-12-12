!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: CFDFacetMatrix11, slave viscosity read through a cyclic quadMap
!
! Two linear triangles share the edge y = 0, x in [0, 1].
! The master cell (0,0), (1,0), (0,1) lies above it, normal (0, -1).
! The slave cell (1,0), (0,0), (0,-1) lies below it, normal (0, 1).
! The shape data is set by hand at three points of the edge.
! Master points: x = 0.25, 0.5, 0.75 with weights 0.2, 0.3, 0.5.
! Slave points: x = 0.75, 0.25, 0.5, so quadMap = [2, 3, 1].
! The viscosity is 1 in the master, and 1, 2, 3 at the slave points.
! For u = |y| the jump is -(1 + muSlave), that is -3, -4, -2 at the
! master points. So u^T K u = 0.2 * 9 + 0.3 * 16 + 0.5 * 4 = 8.6.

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
INTEGER(I4B), PARAMETER :: quadMap(3) = [2, 3, 1]
! u = |y| at master then slave nodes
REAL(DFP), PARAMETER :: kink(6) = [0.0_DFP, 0.0_DFP, 1.0_DFP, &
                                   0.0_DFP, 0.0_DFP, 1.0_DFP]
TYPE(ElemShapeData_) :: master, slave
TYPE(FEVariable_) :: one, muSlave

CALL MakeMaster(master)
CALL MakeSlave(slave)
one = NodalVariable(1.0_DFP, Scalar, Constant)
muSlave = QuadratureVariable([1.0_DFP, 2.0_DFP, 3.0_DFP], Scalar, Space)

! Test 1: mu as a FEVariable
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix11(masterElemSD=master, slaveElemSD=slave, &
                      muMaster=one, muSlave=muSlave, quadMap=quadMap)
  CALL OK(ABS(DOT_PRODUCT(kink, MATMUL(ans, kink)) - 8.6_DFP) &
          .LT. tol, "CFDFacetMatrix11_4: cyclic quadMap gives 8.6")
END BLOCK

! Test 2: mu and tau as a FEVariable
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix11(masterElemSD=master, slaveElemSD=slave, &
                      muMaster=one, muSlave=muSlave, tauvar=one, &
                      quadMap=quadMap)
  CALL OK(ABS(DOT_PRODUCT(kink, MATMUL(ans, kink)) - 8.6_DFP) &
          .LT. tol, "CFDFacetMatrix11_5: cyclic quadMap gives 8.6")
END BLOCK

CONTAINS

!> Master cell: linear triangle (0,0), (1,0), (0,1)
SUBROUTINE MakeMaster(obj)
  TYPE(ElemShapeData_), INTENT(INOUT) :: obj
  !! shape data of the master cell
  INTEGER(I4B) :: ips

  CALL Initiate(obj=obj, nsd=2, xidim=2, nns=3, nips=3)
  obj%N(:, 1) = [0.75_DFP, 0.25_DFP, 0.0_DFP]
  obj%N(:, 2) = [0.5_DFP, 0.5_DFP, 0.0_DFP]
  obj%N(:, 3) = [0.25_DFP, 0.75_DFP, 0.0_DFP]
  obj%ws = [0.2_DFP, 0.3_DFP, 0.5_DFP]
  obj%js = 1.0_DFP
  obj%thickness = 1.0_DFP
  DO ips = 1, 3
    obj%dNdXt(:, 1, ips) = [-1.0_DFP, 1.0_DFP, 0.0_DFP]
    obj%dNdXt(:, 2, ips) = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
    obj%normal(:, ips) = [0.0_DFP, -1.0_DFP, 0.0_DFP]
  END DO
END SUBROUTINE MakeMaster

!> Slave cell: linear triangle (1,0), (0,0), (0,-1)
SUBROUTINE MakeSlave(obj)
  TYPE(ElemShapeData_), INTENT(INOUT) :: obj
  !! shape data of the slave cell
  INTEGER(I4B) :: ips

  CALL Initiate(obj=obj, nsd=2, xidim=2, nns=3, nips=3)
  obj%N(:, 1) = [0.75_DFP, 0.25_DFP, 0.0_DFP]
  obj%N(:, 2) = [0.25_DFP, 0.75_DFP, 0.0_DFP]
  obj%N(:, 3) = [0.5_DFP, 0.5_DFP, 0.0_DFP]
  obj%ws = [0.5_DFP, 0.2_DFP, 0.3_DFP]
  obj%js = 1.0_DFP
  obj%thickness = 1.0_DFP
  DO ips = 1, 3
    obj%dNdXt(:, 1, ips) = [1.0_DFP, -1.0_DFP, 0.0_DFP]
    obj%dNdXt(:, 2, ips) = [0.0_DFP, 1.0_DFP, -1.0_DFP]
    obj%normal(:, ips) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
  END DO
END SUBROUTINE MakeSlave

END PROGRAM main
