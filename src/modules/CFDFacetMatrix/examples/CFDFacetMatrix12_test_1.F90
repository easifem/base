!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: CFDFacetMatrix12, normal-derivative matrix on one facet
!
! The master cell is the linear triangle (0,0), (1,0), (0,1).
! Its facet is the edge y = 0 with outward normal (0, -1).
! The shape data is set by hand at two points x = 0.25, 0.75 with
! weights 0.25 and 0.75, so the edge has length 1.
! For u = y the normal derivative is -1, so u^T K u = 1.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE ElemShapeData_Method, ONLY: Initiate
USE CFDFacetMatrix_Method, ONLY: CFDFacetMatrix12
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! nodal values of u = y and of a constant
REAL(DFP), PARAMETER :: uy(3) = [0.0_DFP, 0.0_DFP, 1.0_DFP]
REAL(DFP), PARAMETER :: one(3) = [1.0_DFP, 1.0_DFP, 1.0_DFP]
TYPE(ElemShapeData_) :: master

CALL MakeMaster(master)

! Test 1: no coefficient, u^T K u = int (du/dn)^2 dS = 1
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix12(elemsd=master)
  CALL OK(SIZE(ans, 1) .EQ. 3 .AND. SIZE(ans, 2) .EQ. 3, &
          "CFDFacetMatrix12_1: shape (nns, nns)")
  CALL OK(ABS(DOT_PRODUCT(uy, MATMUL(ans, uy)) - 1.0_DFP) .LT. tol, &
          "CFDFacetMatrix12_1: u = y gives 1")
  CALL OK(ALL(ABS(MATMUL(ans, one)) .LT. tol), &
          "CFDFacetMatrix12_1: constant u is in the null space")
  CALL OK(ALL(ABS(ans - TRANSPOSE(ans)) .LT. tol), &
          "CFDFacetMatrix12_1: symmetric")
END BLOCK

! Test 2: nCopy repeats the matrix on the diagonal
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :), ans1(:, :)

  ans1 = CFDFacetMatrix12(elemsd=master)
  ans = CFDFacetMatrix12(elemsd=master, nCopy=2)
  CALL OK(SIZE(ans, 1) .EQ. 6 .AND. SIZE(ans, 2) .EQ. 6, &
          "nCopy = 2: shape (2 nns, 2 nns)")
  CALL OK(ALL(ABS(ans(4:6, 4:6) - ans1) .LT. tol), &
          "nCopy = 2: second diagonal block")
  CALL OK(ALL(ABS(ans(1:3, 4:6)) .LT. tol), &
          "nCopy = 2: off-diagonal block is zero")
END BLOCK

! Test 3: real mu scales by mu^2
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix12(elemsd=master, mu=2.0_DFP)
  CALL OK(ABS(DOT_PRODUCT(uy, MATMUL(ans, uy)) - 4.0_DFP) .LT. tol, &
          "CFDFacetMatrix12_2: mu = 2 gives 4")
END BLOCK

! Test 4: real mu and tau at the quadrature points
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ! 4 * (0.25 * 1 + 0.75 * 2) = 7
  ans = CFDFacetMatrix12(elemsd=master, mu=2.0_DFP, &
                      tauvar=QuadratureVariable([1.0_DFP, 2.0_DFP], &
                                                Scalar, Space))
  CALL OK(ABS(DOT_PRODUCT(uy, MATMUL(ans, uy)) - 7.0_DFP) .LT. tol, &
          "CFDFacetMatrix12_3: mu = 2, tau = (1, 2) gives 7")
END BLOCK

! Test 5: mu as a FEVariable
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ! 0.25 * 1 + 0.75 * 4 = 3.25
  ans = CFDFacetMatrix12(elemsd=master, &
                      mu=QuadratureVariable([1.0_DFP, 2.0_DFP], &
                                            Scalar, Space))
  CALL OK(ABS(DOT_PRODUCT(uy, MATMUL(ans, uy)) - 3.25_DFP) .LT. tol, &
          "CFDFacetMatrix12_4: mu = (1, 2) gives 3.25")
END BLOCK

! Test 6: mu and tau as FEVariables
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix12(elemsd=master, &
                      mu=QuadratureVariable([1.0_DFP, 2.0_DFP], &
                                            Scalar, Space), &
                      tauvar=NodalVariable(2.0_DFP, Scalar, Constant))
  CALL OK(ABS(DOT_PRODUCT(uy, MATMUL(ans, uy)) - 6.5_DFP) .LT. tol, &
          "CFDFacetMatrix12_5: mu = (1, 2), tau = 2 gives 6.5")
END BLOCK

CONTAINS

!> Master cell: linear triangle (0,0), (1,0), (0,1), data at two
! points x = 0.25, 0.75 of its edge y = 0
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
