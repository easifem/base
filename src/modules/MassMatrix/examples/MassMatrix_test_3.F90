!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: ViscousBoundaryMassMatrix, linear test and quadratic trial
!
! The facet is a line on [0, h] in 2D with the unit normal n = (0, 1).
! The test functions are linear, with nodes at 0 and h. The trial
! functions are quadratic, with nodes at 0, h and h/2. The scalar mass
! matrix is m = h/6 [1 0 2; 0 1 2]. With constant lambda, mu and rho
! the tangential block is B m and the normal block is (A + B) m, where
! B = sqrt(rho mu) and A + B = sqrt(rho (lambda + 2 mu)).

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MassMatrix_Method, ONLY: ViscousBoundaryMassMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: h = 2.0_DFP
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ElemShapeData_) :: linear, quadratic
TYPE(FEVariable_) :: lambda, mu, rho

CALL FacetElement(h, 2, linear)
CALL FacetElement(h, 3, quadratic)
! B = sqrt(4 * 1) = 2, A + B = sqrt(4 * (2 + 2)) = 4
lambda = QuadratureVariable(2.0_DFP, Scalar, Constant)
mu = QuadratureVariable(1.0_DFP, Scalar, Constant)
rho = QuadratureVariable(4.0_DFP, Scalar, Constant)

! Test 1: 2 test functions and 3 trial functions
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: mexact(2, 3)

  mexact = h / 6.0_DFP * RESHAPE([1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, &
                                  2.0_DFP, 2.0_DFP], [2, 3])
  ans = ViscousBoundaryMassMatrix(test=linear, trial=quadratic, &
                                  lambda=lambda, mu=mu, rho=rho, &
                                  lambdaRank=Scalar, muRank=Scalar, &
                                  rhoRank=Scalar)
  IF (SIZE(ans, 1) .EQ. 4 .AND. SIZE(ans, 2) .EQ. 6) THEN
    CALL OK(.TRUE., "2x3: size is 4 x 6")
    CALL OK(ALL(ABS(ans(1:2, 1:3) - 2.0_DFP * mexact) .LT. tol), &
            "2x3: tangential block is B m")
    CALL OK(ALL(ABS(ans(3:4, 4:6) - 4.0_DFP * mexact) .LT. tol), &
            "2x3: normal block is (A + B) m")
    CALL OK(ALL(ABS(ans(1:2, 4:6)) .LT. tol) .AND. &
            ALL(ABS(ans(3:4, 1:3)) .LT. tol), &
            "2x3: coupling blocks are zero")
  ELSE
    CALL OK(.FALSE., "2x3: size is 4 x 6")
  END IF
END BLOCK

! Test 2: the result does not depend on old values in the heap
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: mexact(2, 2)

  mexact = h / 6.0_DFP * RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], &
                                 [2, 2])
  CALL FillHeap(16)
  ans = ViscousBoundaryMassMatrix(test=linear, trial=linear, &
                                  lambda=lambda, mu=mu, rho=rho, &
                                  lambdaRank=Scalar, muRank=Scalar, &
                                  rhoRank=Scalar)
  CALL OK(ALL(ABS(ans(1:2, 1:2) - 2.0_DFP * mexact) .LT. tol), &
          "dirty heap: tangential block is B m")
  CALL OK(ALL(ABS(ans(3:4, 3:4) - 4.0_DFP * mexact) .LT. tol), &
          "dirty heap: normal block is (A + B) m")
  CALL OK(ALL(ABS(ans(1:2, 3:4)) .LT. tol) .AND. &
          ALL(ABS(ans(3:4, 1:2)) .LT. tol), &
          "dirty heap: coupling blocks are zero")
END BLOCK

CONTAINS

! Leaves freed blocks of n reals with nonzero values in the heap
SUBROUTINE FillHeap(n)
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP), ALLOCATABLE :: a(:), b(:), c(:), d(:)

  ALLOCATE (a(n), b(n), c(n), d(n))
  a = 1.0E+3_DFP
  b = 2.0E+3_DFP
  c = 3.0E+3_DFP
  d = 4.0E+3_DFP
  CALL OK(SUM(a + b + c + d) .GT. 0.0_DFP, "dirty heap: filled")
  DEALLOCATE (a, b, c, d)
END SUBROUTINE FillHeap

! Facet [0, h] x {0} in 2D, 2-point Gauss rule, normal (0, 1).
! It is linear if nns is 2 and quadratic if nns is 3.
SUBROUTINE FacetElement(elen, nns, esd)
  REAL(DFP), INTENT(IN) :: elen
  INTEGER(I4B), INTENT(IN) :: nns
  TYPE(ElemShapeData_), INTENT(INOUT) :: esd
  REAL(DFP) :: xi(2)
  INTEGER(I4B) :: ips

  xi = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  esd%nsd = 2
  esd%xidim = 1
  esd%nns = nns
  esd%nips = 2
  ALLOCATE (esd%N(nns, 2), esd%ws(2), esd%js(2), esd%thickness(2), &
            esd%normal(3, 2))
  esd%ws = 1.0_DFP
  esd%js = elen / 2.0_DFP
  esd%thickness = 1.0_DFP
  esd%normal = 0.0_DFP
  esd%normal(2, :) = 1.0_DFP
  DO ips = 1, 2
    IF (nns .EQ. 2) THEN
      esd%N(1, ips) = 0.5_DFP * (1.0_DFP - xi(ips))
      esd%N(2, ips) = 0.5_DFP * (1.0_DFP + xi(ips))
    ELSE
      esd%N(1, ips) = 0.5_DFP * xi(ips) * (xi(ips) - 1.0_DFP)
      esd%N(2, ips) = 0.5_DFP * xi(ips) * (xi(ips) + 1.0_DFP)
      esd%N(3, ips) = 1.0_DFP - xi(ips)**2
    END IF
  END DO
END SUBROUTINE FacetElement

END PROGRAM main
