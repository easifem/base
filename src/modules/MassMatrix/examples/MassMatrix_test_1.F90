!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: MassMatrix with unit, scalar and matrix density
!
! The element is a linear line element on [0, h] built by hand with a
! 2-point Gauss rule. The rule is exact for the integrands here, so the
! mass matrix is known in closed form: M = h/6 [2 1; 1 2].

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MassMatrix_Method, ONLY: MassMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: h = 2.0_DFP
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ElemShapeData_) :: elemsd
REAL(DFP) :: mexact(2, 2)

CALL LineElement(h, elemsd)
mexact = h / 6.0_DFP * RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], &
                               [2, 2])

! Test 1: unit density, M = h/6 [2 1; 1 2]
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = MassMatrix(test=elemsd, trial=elemsd)
  CALL OK(SIZE(ans, 1) .EQ. 2 .AND. SIZE(ans, 2) .EQ. 2, &
          "unit density: size is nns x nns")
  CALL OK(ALL(ABS(ans - mexact) .LT. tol), "unit density: exact matrix")
END BLOCK

! Test 2: opt = 2 gives 2 diagonal copies of M
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = MassMatrix(test=elemsd, trial=elemsd, opt=2)
  CALL OK(SIZE(ans, 1) .EQ. 4 .AND. SIZE(ans, 2) .EQ. 4, &
          "opt=2: size is 2nns x 2nns")
  CALL OK(ALL(ABS(ans(1:2, 1:2) - mexact) .LT. tol) .AND. &
          ALL(ABS(ans(3:4, 3:4) - mexact) .LT. tol), &
          "opt=2: diagonal blocks equal M")
  CALL OK(ALL(ABS(ans(1:2, 3:4)) .LT. tol) .AND. &
          ALL(ABS(ans(3:4, 1:2)) .LT. tol), &
          "opt=2: off-diagonal blocks are zero")
END BLOCK

! Test 3: nodal scalar density rho = [2, 4]
! M(I,J) = int N_I rho N_J = h [5/6 1/2; 1/2 7/6]
BLOCK
  TYPE(FEVariable_) :: rho
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: expected(2, 2)

  rho = NodalVariable([2.0_DFP, 4.0_DFP], Scalar, Space)
  expected = h * RESHAPE([5.0_DFP / 6.0_DFP, 0.5_DFP, 0.5_DFP, &
                          7.0_DFP / 6.0_DFP], [2, 2])

  ans = MassMatrix(test=elemsd, trial=elemsd, rho=rho, rhorank=Scalar)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "scalar rho: exact matrix")

  ans = MassMatrix(test=elemsd, trial=elemsd, rho=rho, rhorank=Scalar, &
                   opt=3)
  CALL OK(SIZE(ans, 1) .EQ. 6 .AND. &
          ALL(ABS(ans(5:6, 5:6) - expected) .LT. tol), &
          "scalar rho, opt=3: third diagonal block")
END BLOCK

! Test 4: constant matrix density C, block (a, b) equals C(a, b) * M
BLOCK
  TYPE(FEVariable_) :: rho
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: cmat(2, 2), expected(4, 4)

  cmat = RESHAPE([1.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP], [2, 2])
  rho = QuadratureVariable(cmat, Matrix, Constant)
  ! block (a, b) of expected is C(a, b) * M
  expected(1:2, 1:2) = cmat(1, 1) * mexact
  expected(3:4, 1:2) = cmat(2, 1) * mexact
  expected(1:2, 3:4) = cmat(1, 2) * mexact
  expected(3:4, 3:4) = cmat(2, 2) * mexact

  ans = MassMatrix(test=elemsd, trial=elemsd, rho=rho, rhorank=Matrix)
  CALL OK(SIZE(ans, 1) .EQ. 4 .AND. SIZE(ans, 2) .EQ. 4, &
          "matrix rho: size is 2nns x 2nns")
  CALL OK(ALL(ABS(ans - expected) .LT. tol), &
          "matrix rho: block (a, b) = C(a, b) M")
END BLOCK

CONTAINS

! Linear line element [0, h] with a 2-point Gauss rule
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
