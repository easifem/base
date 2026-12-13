!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: CFDFacetMatrix3, normal viscous traction against a scalar
!
! The master cell is the linear triangle (0,0), (1,0), (0,1).
! Its facet is the edge y = 0 with outward normal (0, -1).
! The shape data is set by hand at two points x = 0.25, 0.75 with
! weights 0.25 and 0.75, so the edge has length 1.
! With opt = 1, rows are velocity DOFs (x components of the 3 nodes,
! then y components) and columns are the scalar (pressure) nodes:
! K(i I, J) = int mu n . (grad v + grad v^T) n N^J dS, v = N^I e_i.
! For u = (0, y), n . (grad u + grad u^T) n = 2.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE ElemShapeData_Method, ONLY: Initiate
USE CFDFacetMatrix_Method, ONLY: CFDFacetMatrix3
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! stretch u = (0, y)
REAL(DFP), PARAMETER :: stretch(6) = [0.0_DFP, 0.0_DFP, 0.0_DFP, &
                                      0.0_DFP, 0.0_DFP, 1.0_DFP]
REAL(DFP), PARAMETER :: one(3) = [1.0_DFP, 1.0_DFP, 1.0_DFP]
! int N^J dS with weights 0.25, 0.75
REAL(DFP), PARAMETER :: intN(3) = [0.375_DFP, 0.625_DFP, 0.0_DFP]
! int tau N^J dS with tau = 1, 2 at the points
REAL(DFP), PARAMETER :: intTauN(3) = [0.5625_DFP, 1.1875_DFP, 0.0_DFP]
TYPE(ElemShapeData_) :: master
TYPE(FEVariable_) :: var12

CALL MakeMaster(master)
var12 = QuadratureVariable([1.0_DFP, 2.0_DFP], Scalar, Space)

! Test 1: no coefficient, opt = 1
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix3(elemsd=master, opt=1)
  CALL OK(SIZE(ans, 1) .EQ. 6 .AND. SIZE(ans, 2) .EQ. 3, &
          "CFDFacetMatrix3_1: opt = 1, shape (nsd nns, nns)")
  CALL OK(ALL(ABS(MATMUL(stretch, ans) - 2.0_DFP * intN) .LT. tol), &
          "CFDFacetMatrix3_1: u = (0, y) gives 2 int N")
  CALL OK(ABS(DOT_PRODUCT(stretch, MATMUL(ans, one)) - 2.0_DFP) &
          .LT. tol, "CFDFacetMatrix3_1: with p = 1 gives 2")
END BLOCK

! Test 2: opt = 2 moves the component index to the columns
BLOCK
  REAL(DFP), ALLOCATABLE :: ans1(:, :), ans2(:, :)
  INTEGER(I4B) :: jj

  ans1 = CFDFacetMatrix3(elemsd=master, opt=1)
  ans2 = CFDFacetMatrix3(elemsd=master, opt=2)
  CALL OK(SIZE(ans2, 1) .EQ. 3 .AND. SIZE(ans2, 2) .EQ. 6, &
          "CFDFacetMatrix3_1: opt = 2, shape (nns, nsd nns)")
  DO jj = 1, 2
    CALL OK(ALL(ABS(ans2(:, 3 * jj - 2:3 * jj) &
                    - ans1(3 * jj - 2:3 * jj, :)) .LT. tol), &
            "CFDFacetMatrix3_1: opt = 2 block jj = opt = 1 block jj")
  END DO
END BLOCK

! Test 3: real mu, and real mu with tau
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix3(elemsd=master, mu=2.0_DFP, opt=1)
  CALL OK(ALL(ABS(MATMUL(stretch, ans) - 4.0_DFP * intN) .LT. tol), &
          "CFDFacetMatrix3_2: mu = 2")

  ans = CFDFacetMatrix3(elemsd=master, mu=2.0_DFP, tauvar=var12, opt=1)
  CALL OK(ALL(ABS(MATMUL(stretch, ans) - 4.0_DFP * intTauN) .LT. tol), &
          "CFDFacetMatrix3_3: mu = 2, tau = (1, 2)")
END BLOCK

! Test 4: mu as a FEVariable, with and without tau
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = CFDFacetMatrix3(elemsd=master, mu=var12, opt=1)
  CALL OK(ALL(ABS(MATMUL(stretch, ans) - 2.0_DFP * intTauN) .LT. tol), &
          "CFDFacetMatrix3_4: mu = (1, 2)")

  ans = CFDFacetMatrix3(elemsd=master, mu=var12, &
                     tauvar=NodalVariable(2.0_DFP, Scalar, Constant), &
                     opt=1)
  CALL OK(ALL(ABS(MATMUL(stretch, ans) - 4.0_DFP * intTauN) .LT. tol), &
          "CFDFacetMatrix3_5: mu = (1, 2), tau = 2")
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
