!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: GravityForceVector_ when c or gravity is smaller than nsd
!
! Missing rows of c and missing entries of gravity count as zero.
!
! The element is the triangle (0, 0), (1, 0), (0, 1) with one quadrature
! point. Its area is 1/2, so for a constant vector v = c g
! F = [-v1 - v2, v1, v2] / 2.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE FEVariable_Method, ONLY: QuadratureVariable
USE ForceVector_Method, ONLY: GravityForceVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

TYPE(ElemShapeData_) :: elemsd
TYPE(FEVariable_) :: cfull, csmall
REAL(DFP) :: ans(3), mat2(2, 2), mat1(1, 1), g(2)
INTEGER(I4B) :: tsize

CALL TriangleElement(elemsd)
mat2 = RESHAPE([1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], [2, 2])
mat1 = 3.0_DFP
cfull = QuadratureVariable(mat2, Matrix, Constant)
csmall = QuadratureVariable(mat1, Matrix, Constant)

! Test 1: c has fewer rows than nsd, v = (3 * 2, 0)
BLOCK
  g = [2.0_DFP, 50.0_DFP]
  ! The first call leaves a nonzero second entry in the work vector
  CALL GravityForceVector_(test=elemsd, c=cfull, crank=Matrix, &
                           gravity=g, ans=ans, tsize=tsize)
  CALL GravityForceVector_(test=elemsd, c=csmall, crank=Matrix, &
                           gravity=g, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 3, "1x1 c: tsize = nns")
  CALL OK(ALL(ABS(ans - [-3.0_DFP, 3.0_DFP, 0.0_DFP]) .LT. tol), &
          "1x1 c: the missing row counts as zero")
END BLOCK

! Test 2: gravity has fewer entries than c has columns, v = (2, 0)
BLOCK
  g = [2.0_DFP, 50.0_DFP]
  CALL GravityForceVector_(test=elemsd, c=cfull, crank=Matrix, &
                           gravity=g(1:1), ans=ans, tsize=tsize)
  CALL OK(ALL(ABS(ans - [-1.0_DFP, 1.0_DFP, 0.0_DFP]) .LT. tol), &
          "short gravity: the missing entry counts as zero")
END BLOCK

CONTAINS

! Linear triangle (0, 0), (1, 0), (0, 1) with one quadrature point
SUBROUTINE TriangleElement(esd)
  TYPE(ElemShapeData_), INTENT(INOUT) :: esd

  esd%nsd = 2
  esd%xidim = 2
  esd%nns = 3
  esd%nips = 1
  ALLOCATE (esd%N(3, 1), esd%dNdXt(3, 2, 1), esd%ws(1), esd%js(1), &
            esd%thickness(1))
  esd%N = 1.0_DFP / 3.0_DFP
  esd%dNdXt(:, 1, 1) = [-1.0_DFP, 1.0_DFP, 0.0_DFP]
  esd%dNdXt(:, 2, 1) = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
  esd%ws = 0.5_DFP
  esd%js = 1.0_DFP
  esd%thickness = 1.0_DFP
END SUBROUTINE TriangleElement

END PROGRAM main
