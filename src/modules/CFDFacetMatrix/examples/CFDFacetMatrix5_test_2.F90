!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: CFDFacetMatrix5 does not depend on the old contents of memory
!
! Two linear triangles share the edge y = 0, x in [0, 1].
! The master cell (0,0), (1,0), (0,1) lies above it, normal (0, -1).
! The slave cell (1,0), (0,0), (0,-1) lies below it, normal (0, 1).
! The program fills the heap with huge numbers and frees it before each
! call. The result must still be the facet integral.
! All coefficients are 1, so the six versions give the same matrix.
! For u = (0, |y|), contracting u with the rows gives -2 dN^J / dy.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE ElemShapeData_Method, ONLY: Initiate
USE CFDFacetMatrix_Method, ONLY: CFDFacetMatrix5
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: one = 1.0_DFP
INTEGER(I4B), PARAMETER :: quadMap(2) = [2, 1]
TYPE(ElemShapeData_) :: master, slave
TYPE(FEVariable_) :: var

CALL MakeMaster(master)
CALL MakeSlave(slave)
var = NodalVariable(1.0_DFP, Scalar, Constant)

! Test 1: no coefficient
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  CALL DirtyHeap()
  ans = CFDFacetMatrix5(masterElemSD=master, slaveElemSD=slave, &
                     quadMap=quadMap, opt=1)
  CALL Check(ans, "CFDFacetMatrix5_1: independent of old memory")
END BLOCK

! Test 2: real coefficients
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  CALL DirtyHeap()
  ans = CFDFacetMatrix5(masterElemSD=master, slaveElemSD=slave, &
                     muMaster=one, muSlave=one, &
                     quadMap=quadMap, opt=1)
  CALL Check(ans, "CFDFacetMatrix5_2: independent of old memory")

  CALL DirtyHeap()
  ans = CFDFacetMatrix5(masterElemSD=master, slaveElemSD=slave, &
                     muMaster=one, muSlave=one, &
                     tauMaster=one, tauSlave=one, &
                     quadMap=quadMap, opt=1)
  CALL Check(ans, "CFDFacetMatrix5_3: independent of old memory")
END BLOCK

! Test 3: FEVariable coefficients
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  CALL DirtyHeap()
  ans = CFDFacetMatrix5(masterElemSD=master, slaveElemSD=slave, &
                     muMaster=var, muSlave=var, &
                     quadMap=quadMap, opt=1)
  CALL Check(ans, "CFDFacetMatrix5_4: independent of old memory")

  CALL DirtyHeap()
  ans = CFDFacetMatrix5(masterElemSD=master, slaveElemSD=slave, &
                     muMaster=one, muSlave=one, &
                     tauMaster=var, tauSlave=var, &
                     quadMap=quadMap, opt=1)
  CALL Check(ans, "CFDFacetMatrix5_5: independent of old memory")

  CALL DirtyHeap()
  ans = CFDFacetMatrix5(masterElemSD=master, slaveElemSD=slave, &
                     muMaster=var, muSlave=var, &
                     tauMaster=var, tauSlave=var, &
                     quadMap=quadMap, opt=1)
  CALL Check(ans, "CFDFacetMatrix5_6: independent of old memory")
END BLOCK

CONTAINS

!> Check the result against the exact facet integral
SUBROUTINE Check(ans, msg)
  REAL(DFP), INTENT(IN) :: ans(:, :)
  !! matrix of CFDFacetMatrix5 with opt = 1
  CHARACTER(*), INTENT(IN) :: msg
  !! label of the check
  REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
  ! u = (0, |y|)
  REAL(DFP), PARAMETER :: kink(12) = [0.0_DFP, 0.0_DFP, 0.0_DFP, &
                                      0.0_DFP, 0.0_DFP, 0.0_DFP, &
                                      0.0_DFP, 0.0_DFP, 1.0_DFP, &
                                      0.0_DFP, 0.0_DFP, 1.0_DFP]
  ! -2 dN^J / dy at master then slave nodes
  REAL(DFP), PARAMETER :: r(6) = [2.0_DFP, 0.0_DFP, -2.0_DFP, &
                                  0.0_DFP, -2.0_DFP, 2.0_DFP]

  CALL OK(ALL(ABS(MATMUL(kink, ans) - r) .LT. tol), msg)
END SUBROUTINE Check

!> Fill blocks of the size of the work array of CFDFacetMatrix5 with huge
! numbers, then free them
SUBROUTINE DirtyHeap()
  ! 6 nodes by 6 nodes by 2 components
  INTEGER(I4B), PARAMETER :: n = 72
  REAL(DFP), ALLOCATABLE, VOLATILE :: a(:), b(:), c(:)

  ALLOCATE (a(n), b(n), c(n))
  a = HUGE(1.0_DFP)
  b = HUGE(1.0_DFP)
  c = HUGE(1.0_DFP)
  DEALLOCATE (a, b, c)
END SUBROUTINE DirtyHeap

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
