!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: CFDFacetMatrix11_5 does not depend on the old contents of memory
!
! Two linear triangles share the edge y = 0, x in [0, 1].
! The master cell (0,0), (1,0), (0,1) lies above it, normal (0, -1).
! The slave cell (1,0), (0,0), (0,-1) lies below it, normal (0, 1).
! The program fills the heap with huge numbers and frees it before the
! call. The result must still be the facet integral.
! All coefficients are 1.
! A smooth u = y has no jump, so K u = 0.
! A kink u = |y| has jump -2, so u^T K u = 4.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE ElemShapeData_Method, ONLY: Initiate
USE CFDFacetMatrix_Method, ONLY: CFDFacetMatrix11
USE FEVariable_Method, ONLY: NodalVariable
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
TYPE(FEVariable_) :: var

CALL MakeMaster(master)
CALL MakeSlave(slave)
var = NodalVariable(1.0_DFP, Scalar, Constant)

! Test 1: FEVariable mu and tau
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  CALL DirtyHeap()
  ans = CFDFacetMatrix11(masterElemSD=master, slaveElemSD=slave, &
                      muMaster=var, muSlave=var, tauvar=var, &
                      quadMap=quadMap)
  CALL OK(ALL(ABS(MATMUL(ans, smooth)) .LT. tol), &
          "CFDFacetMatrix11_5: smooth u has no jump")
  CALL OK(ABS(DOT_PRODUCT(kink, MATMUL(ans, kink)) - 4.0_DFP) .LT. tol, &
          "CFDFacetMatrix11_5: kink u gives 4")
END BLOCK

CONTAINS

!> Fill blocks of the size of the result of CFDFacetMatrix11 with huge
! numbers, then free them
SUBROUTINE DirtyHeap()
  ! 6 nodes by 6 nodes
  INTEGER(I4B), PARAMETER :: n = 36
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
