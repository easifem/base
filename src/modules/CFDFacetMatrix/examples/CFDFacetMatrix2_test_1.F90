!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: CFDFacetMatrix2, viscous traction matrix on one facet
!
! The master cell is the linear triangle (0,0), (1,0), (0,1).
! Its facet is the edge y = 0 with outward normal (0, -1).
! The shape data is set by hand at two points x = 0.25, 0.75 with
! weights 0.25 and 0.75, so the edge has length 1.
! A velocity vector holds the x components of the 3 nodes, then the
! y components.
! CFDFacetMatrix2 gives u^T K u = int mu^2 |(grad u + grad u^T) n|^2 dS.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE ElemShapeData_Method, ONLY: Initiate
USE CFDFacetMatrix_Method, ONLY: CFDFacetMatrix2
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! rigid rotation u = (-y, x)
REAL(DFP), PARAMETER :: rotation(6) = [0.0_DFP, 0.0_DFP, -1.0_DFP, &
                                       0.0_DFP, 1.0_DFP, 0.0_DFP]
! shear u = (y, 0): (grad u + grad u^T) n = (-1, 0)
REAL(DFP), PARAMETER :: shear(6) = [0.0_DFP, 0.0_DFP, 1.0_DFP, &
                                    0.0_DFP, 0.0_DFP, 0.0_DFP]
TYPE(ElemShapeData_) :: master
TYPE(FEVariable_) :: tau12

CALL MakeMaster(master)
tau12 = QuadratureVariable([1.0_DFP, 2.0_DFP], Scalar, Space)

! Test 1: no coefficient
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix2(elemsd=master)
  CALL OK(SIZE(ans, 1) .EQ. 6 .AND. SIZE(ans, 2) .EQ. 6, &
          "CFDFacetMatrix2_1: shape (nsd nns, nsd nns)")
  CALL OK(ALL(ABS(MATMUL(ans, rotation)) .LT. tol), &
          "CFDFacetMatrix2_1: rigid rotation gives zero")
  CALL OK(ABS(DOT_PRODUCT(shear, MATMUL(ans, shear)) - 1.0_DFP) &
          .LT. tol, "CFDFacetMatrix2_1: shear gives 1")
END BLOCK

! Test 2: real mu, and real mu with tau
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix2(elemsd=master, mu=2.0_DFP)
  CALL OK(ABS(DOT_PRODUCT(shear, MATMUL(ans, shear)) - 4.0_DFP) &
          .LT. tol, "CFDFacetMatrix2_2: mu = 2 gives 4")

  ! 4 * (0.25 * 1 + 0.75 * 2) = 7
  ans = CFDFacetMatrix2(elemsd=master, mu=2.0_DFP, tauvar=tau12)
  CALL OK(ABS(DOT_PRODUCT(shear, MATMUL(ans, shear)) - 7.0_DFP) &
          .LT. tol, "CFDFacetMatrix2_3: mu = 2, tau = (1, 2) gives 7")
END BLOCK

! Test 3: mu as a FEVariable, with and without tau
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ! 0.25 * 1 + 0.75 * 4 = 3.25
  ans = CFDFacetMatrix2(elemsd=master, mu=tau12)
  CALL OK(ABS(DOT_PRODUCT(shear, MATMUL(ans, shear)) - 3.25_DFP) &
          .LT. tol, "CFDFacetMatrix2_4: mu = (1, 2) gives 3.25")

  ans = CFDFacetMatrix2(elemsd=master, mu=tau12, &
                     tauvar=NodalVariable(2.0_DFP, Scalar, Constant))
  CALL OK(ABS(DOT_PRODUCT(shear, MATMUL(ans, shear)) - 6.5_DFP) &
          .LT. tol, "CFDFacetMatrix2_5: mu = (1, 2), tau = 2 gives 6.5")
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
