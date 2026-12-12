!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: CFDFacetMatrix5, the viscosity scales the whole traction
!
! Two linear triangles share the edge y = 0, x in [0, 1].
! The master cell (0,0), (1,0), (0,1) lies above it, normal (0, -1).
! The slave cell (1,0), (0,0), (0,-1) lies below it, normal (0, 1).
! The slave lists its points in the opposite order, so
! quadMap = [2, 1].
! For u = (0, x), grad(u) n = 0 and transpose(grad(u)) n = (n_y, 0).
! The traction jump is (muSlave - muMaster, 0), so contracting u with
! the rows gives 0.5 int (muSlave - muMaster) dS dN^J / dx.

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

REAL(DFP), PARAMETER :: mu1 = 2.0_DFP, mu2 = 3.0_DFP
REAL(DFP), PARAMETER :: one = 1.0_DFP
INTEGER(I4B), PARAMETER :: quadMap(2) = [2, 1]
TYPE(ElemShapeData_) :: master, slave
TYPE(FEVariable_) :: muMaster, muSlave, tau

CALL MakeMaster(master)
CALL MakeSlave(slave)
tau = NodalVariable(1.0_DFP, Scalar, Constant)
! master points x = 0.25, 0.75; slave points x = 0.75, 0.25
muMaster = QuadratureVariable([3.0_DFP, 5.0_DFP], Scalar, Space)
muSlave = QuadratureVariable([1.0_DFP, 2.0_DFP], Scalar, Space)

! Test 1: real mu, int (muSlave - muMaster) dS = 1
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix5(masterElemSD=master, slaveElemSD=slave, &
                     muMaster=mu1, muSlave=mu2, &
                     quadMap=quadMap, opt=1)
  CALL Check(ans, 1.0_DFP, "CFDFacetMatrix5_2: mu scales all terms")

  ans = CFDFacetMatrix5(masterElemSD=master, slaveElemSD=slave, &
                     muMaster=mu1, muSlave=mu2, &
                     tauMaster=one, tauSlave=one, &
                     quadMap=quadMap, opt=1)
  CALL Check(ans, 1.0_DFP, "CFDFacetMatrix5_3: mu scales all terms")

  ans = CFDFacetMatrix5(masterElemSD=master, slaveElemSD=slave, &
                     muMaster=mu1, muSlave=mu2, &
                     tauMaster=tau, tauSlave=tau, &
                     quadMap=quadMap, opt=1)
  CALL Check(ans, 1.0_DFP, "CFDFacetMatrix5_5: mu scales all terms")
END BLOCK

! Test 2: mu as a FEVariable
! int (muSlave - muMaster) dS = 0.25 * (2 - 3) + 0.75 * (1 - 5)
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix5(masterElemSD=master, slaveElemSD=slave, &
                     muMaster=muMaster, muSlave=muSlave, &
                     quadMap=quadMap, opt=1)
  CALL Check(ans, -3.25_DFP, "CFDFacetMatrix5_4: mu scales all terms")

  ans = CFDFacetMatrix5(masterElemSD=master, slaveElemSD=slave, &
                     muMaster=muMaster, muSlave=muSlave, &
                     tauMaster=tau, tauSlave=tau, &
                     quadMap=quadMap, opt=1)
  CALL Check(ans, -3.25_DFP, "CFDFacetMatrix5_6: mu scales all terms")
END BLOCK

CONTAINS

!> Check the result for u = (0, x) against the exact integral
SUBROUTINE Check(ans, jump, msg)
  REAL(DFP), INTENT(IN) :: ans(:, :)
  !! matrix of CFDFacetMatrix5 with opt = 1
  REAL(DFP), INTENT(IN) :: jump
  !! integral of muSlave - muMaster
  CHARACTER(*), INTENT(IN) :: msg
  !! label of the check
  REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
  ! u = (0, x)
  REAL(DFP), PARAMETER :: u(12) = [0.0_DFP, 0.0_DFP, 0.0_DFP, &
                                   0.0_DFP, 0.0_DFP, 0.0_DFP, &
                                   0.0_DFP, 1.0_DFP, 0.0_DFP, &
                                   1.0_DFP, 0.0_DFP, 0.0_DFP]
  ! dN^J / dx at master then slave nodes
  REAL(DFP), PARAMETER :: dNdx(6) = [-1.0_DFP, 1.0_DFP, 0.0_DFP, &
                                     1.0_DFP, -1.0_DFP, 0.0_DFP]

  CALL OK(ALL(ABS(MATMUL(u, ans) - 0.5_DFP * jump * dNdx) .LT. tol), msg)
END SUBROUTINE Check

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
