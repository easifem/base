!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: CFDFacetMatrix22, normal derivative against the scalar
!
! The master cell is the linear triangle (0,0), (1,0), (0,1).
! Its facet is the edge y = 0 with outward normal (0, -1).
! The shape data is set by hand at two points x = 0.25, 0.75 with
! weights 0.25 and 0.75, so the edge has length 1.
! K(I, J) = int tau dN^I / dn N^J dS, the transpose of CFDFacetMatrix21.
! For q = y, dq/dn = -1, so q K = -int N.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE ElemShapeData_Method, ONLY: Initiate
USE CFDFacetMatrix_Method, ONLY: CFDFacetMatrix21
USE CFDFacetMatrix_Method, ONLY: CFDFacetMatrix22
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! nodal values of q = y and of a constant
REAL(DFP), PARAMETER :: qy(3) = [0.0_DFP, 0.0_DFP, 1.0_DFP]
REAL(DFP), PARAMETER :: one(3) = [1.0_DFP, 1.0_DFP, 1.0_DFP]
! int N^J dS with weights 0.25, 0.75
REAL(DFP), PARAMETER :: intN(3) = [0.375_DFP, 0.625_DFP, 0.0_DFP]
! int tau N^J dS with tau = 1, 2 at the points
REAL(DFP), PARAMETER :: intTauN(3) = [0.5625_DFP, 1.1875_DFP, 0.0_DFP]
TYPE(ElemShapeData_) :: master

CALL MakeMaster(master)

! Test 1: no coefficient
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :), trans(:, :)

  ans = CFDFacetMatrix22(elemsd=master)
  trans = TRANSPOSE(CFDFacetMatrix21(elemsd=master))
  CALL OK(SIZE(ans, 1) .EQ. 3 .AND. SIZE(ans, 2) .EQ. 3, &
          "CFDFacetMatrix22_1: shape (nns, nns)")
  CALL OK(ALL(ABS(MATMUL(qy, ans) + intN) .LT. tol), &
          "CFDFacetMatrix22_1: q = y gives -int N")
  CALL OK(ALL(ABS(MATMUL(one, ans)) .LT. tol), &
          "CFDFacetMatrix22_1: constant q gives zero")
  CALL OK(ALL(ABS(ans - trans) .LT. tol), &
          "CFDFacetMatrix22_1: transpose of CFDFacetMatrix21_1")
END BLOCK

! Test 2: real tau
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix22(elemsd=master, tauvar=2.0_DFP)
  CALL OK(ALL(ABS(MATMUL(qy, ans) + 2.0_DFP * intN) .LT. tol), &
          "CFDFacetMatrix22_2: tau = 2")
END BLOCK

! Test 3: tau as a FEVariable
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix22(elemsd=master, &
                      tauvar=QuadratureVariable([1.0_DFP, 2.0_DFP], &
                                                Scalar, Space))
  CALL OK(ALL(ABS(MATMUL(qy, ans) + intTauN) .LT. tol), &
          "CFDFacetMatrix22_3: tau = (1, 2)")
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

END PROGRAM main
