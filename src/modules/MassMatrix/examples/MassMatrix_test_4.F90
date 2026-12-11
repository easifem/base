!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: MassMatrix with a vector density, the four layouts of opt
!
! The element is a linear line element on [0, h] built by hand with a
! 2-point Gauss rule, so the scalar mass matrix is m = h/6 [2 1; 1 2].
! The vector density v has 2 components.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MassMatrix_Method, ONLY: MassMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: h = 2.0_DFP
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: v(2) = [2.0_DFP, 3.0_DFP]
TYPE(ElemShapeData_) :: elemsd
TYPE(FEVariable_) :: rho
REAL(DFP) :: m(2, 2)

CALL LineElement(h, elemsd)
m = h / 6.0_DFP * RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2])
rho = QuadratureVariable(v, Vector, Constant)

! Test 1: opt = 1 stacks the blocks v(i) m in one block column
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: expected(4, 2)

  ans = MassMatrix(test=elemsd, trial=elemsd, rho=rho, rhorank=Vector, &
                   opt=1)
  expected(1:2, :) = v(1) * m
  expected(3:4, :) = v(2) * m
  CALL OK(IsSame(ans, expected), "opt=1: block (i, 1) = v(i) m")
END BLOCK

! Test 2: opt = 2 puts the blocks v(i) m in one block row
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: expected(2, 4)

  ans = MassMatrix(test=elemsd, trial=elemsd, rho=rho, rhorank=Vector, &
                   opt=2)
  expected(:, 1:2) = v(1) * m
  expected(:, 3:4) = v(2) * m
  CALL OK(IsSame(ans, expected), "opt=2: block (1, i) = v(i) m")
END BLOCK

! Test 3: opt = 3 puts the blocks v(i) m on the diagonal
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: expected(4, 4)

  ans = MassMatrix(test=elemsd, trial=elemsd, rho=rho, rhorank=Vector, &
                   opt=3)
  expected = 0.0_DFP
  expected(1:2, 1:2) = v(1) * m
  expected(3:4, 3:4) = v(2) * m
  CALL OK(IsSame(ans, expected), "opt=3: block (i, i) = v(i) m")
END BLOCK

! Test 4: opt = 4 gives the full matrix of blocks v(i) v(j) m
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: expected(4, 4)

  ans = MassMatrix(test=elemsd, trial=elemsd, rho=rho, rhorank=Vector, &
                   opt=4)
  expected(1:2, 1:2) = v(1) * v(1) * m
  expected(3:4, 1:2) = v(2) * v(1) * m
  expected(1:2, 3:4) = v(1) * v(2) * m
  expected(3:4, 3:4) = v(2) * v(2) * m
  CALL OK(IsSame(ans, expected), "opt=4: block (i, j) = v(i) v(j) m")
END BLOCK

! Test 5: nodal density, v(1) = [2, 4] and v(2) = [1, 1] at the nodes
! int N_I v(1) N_J = h [5/6 1/2; 1/2 7/6]
BLOCK
  TYPE(FEVariable_) :: nodalRho
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: expected(4, 2), vals(2, 2)

  vals(1, :) = [2.0_DFP, 4.0_DFP]
  vals(2, :) = 1.0_DFP
  nodalRho = NodalVariable(vals, Vector, Space)
  ans = MassMatrix(test=elemsd, trial=elemsd, rho=nodalRho, &
                   rhorank=Vector, opt=1)
  expected(1:2, :) = h * RESHAPE([5.0_DFP / 6.0_DFP, 0.5_DFP, 0.5_DFP, &
                                  7.0_DFP / 6.0_DFP], [2, 2])
  expected(3:4, :) = m
  CALL OK(IsSame(ans, expected), "nodal density, opt=1")
END BLOCK

! Test 6: a value of opt that is not valid gives an empty matrix
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = MassMatrix(test=elemsd, trial=elemsd, rho=rho, rhorank=Vector, &
                   opt=5)
  CALL OK(SIZE(ans) .EQ. 0, "opt=5: empty matrix")
END BLOCK

CONTAINS

! True if a and b have the same shape and the same values
FUNCTION IsSame(a, b) RESULT(isok)
  REAL(DFP), ALLOCATABLE, INTENT(IN) :: a(:, :)
  REAL(DFP), INTENT(IN) :: b(:, :)
  LOGICAL :: isok

  isok = ALLOCATED(a)
  IF (isok) isok = ALL(SHAPE(a) .EQ. SHAPE(b))
  IF (isok) isok = ALL(ABS(a - b) .LT. tol)
END FUNCTION IsSame

! Linear line element [0, elen] with a 2-point Gauss rule
SUBROUTINE LineElement(elen, esd)
  REAL(DFP), INTENT(IN) :: elen
  TYPE(ElemShapeData_), INTENT(INOUT) :: esd
  REAL(DFP) :: xi(2)
  INTEGER(I4B) :: ips

  xi = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  esd%nsd = 1
  esd%xidim = 1
  esd%nns = 2
  esd%nips = 2
  ALLOCATE (esd%N(2, 2), esd%ws(2), esd%js(2), esd%thickness(2))
  esd%ws = 1.0_DFP
  esd%js = elen / 2.0_DFP
  esd%thickness = 1.0_DFP
  DO ips = 1, 2
    esd%N(1, ips) = 0.5_DFP * (1.0_DFP - xi(ips))
    esd%N(2, ips) = 0.5_DFP * (1.0_DFP + xi(ips))
  END DO
END SUBROUTINE LineElement

END PROGRAM main
