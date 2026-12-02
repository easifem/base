!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: ViscousBoundaryMassMatrix on a facet with normal (0, 1)
!
! The facet is a linear line element on [0, h] in 2D, built by hand
! with a 2-point Gauss rule and the unit normal n = (0, 1). With
! constant lambda, mu and rho the matrix is
!
! M(I a, J b) = (A n_a n_b + B delta_ab) m(I, J)
!
! with B = sqrt(rho mu), A = sqrt(rho (lambda + 2 mu)) - B and
! m = h/6 [2 1; 1 2]. Row (a-1)*nns + I and column (b-1)*nns + J hold
! the entry for node I, J and direction a, b.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MassMatrix_Method, ONLY: MassMatrix
USE MassMatrix_Method, ONLY: ViscousBoundaryMassMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: h = 2.0_DFP
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ElemShapeData_) :: elemsd
TYPE(FEVariable_) :: lambda, mu, rho
REAL(DFP) :: mexact(2, 2)

CALL FacetElement(h, elemsd)
mexact = h / 6.0_DFP * RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], &
                               [2, 2])
! B = sqrt(4 * 1) = 2, A + B = sqrt(4 * (2 + 2)) = 4
lambda = QuadratureVariable(2.0_DFP, Scalar, Constant)
mu = QuadratureVariable(1.0_DFP, Scalar, Constant)
rho = QuadratureVariable(4.0_DFP, Scalar, Constant)

! Test 1: ViscousBoundaryMassMatrix, normal (0, 1)
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = ViscousBoundaryMassMatrix(test=elemsd, trial=elemsd, &
                                  lambda=lambda, mu=mu, rho=rho, &
                                  lambdaRank=Scalar, muRank=Scalar, &
                                  rhoRank=Scalar)
  CALL OK(SIZE(ans, 1) .EQ. 4 .AND. SIZE(ans, 2) .EQ. 4, &
          "viscous: size is nsd*nns x nsd*nns")
  CALL OK(ALL(ABS(ans(1:2, 1:2) - 2.0_DFP * mexact) .LT. tol), &
          "viscous: tangential block is B m")
  CALL OK(ALL(ABS(ans(3:4, 3:4) - 4.0_DFP * mexact) .LT. tol), &
          "viscous: normal block is (A + B) m")
  CALL OK(ALL(ABS(ans(1:2, 3:4)) .LT. tol) .AND. &
          ALL(ABS(ans(3:4, 1:2)) .LT. tol), &
          "viscous: coupling blocks are zero")
END BLOCK

! Test 2: the generic MassMatrix gives the same matrix
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :), ans2(:, :)

  ans = ViscousBoundaryMassMatrix(test=elemsd, trial=elemsd, &
                                  lambda=lambda, mu=mu, rho=rho, &
                                  lambdaRank=Scalar, muRank=Scalar, &
                                  rhoRank=Scalar)
  ans2 = MassMatrix(test=elemsd, trial=elemsd, lambda=lambda, mu=mu, &
                    rho=rho, lambdaRank=Scalar, muRank=Scalar, &
                    rhoRank=Scalar)
  CALL OK(ALL(ABS(ans - ans2) .LT. tol), "viscous: same as MassMatrix")
END BLOCK

CONTAINS

! Linear facet [0, h] x {0} in 2D, 2-point Gauss rule, normal (0, 1)
SUBROUTINE FacetElement(elen, esd)
  REAL(DFP), INTENT(IN) :: elen
  TYPE(ElemShapeData_), INTENT(INOUT) :: esd
  REAL(DFP) :: xi(2)
  INTEGER(I4B) :: ips

  xi = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  esd%nsd = 2
  esd%xidim = 1
  esd%nns = 2
  esd%nips = 2
  ALLOCATE (esd%N(2, 2), esd%ws(2), esd%js(2), esd%thickness(2), &
            esd%normal(3, 2))
  esd%ws = 1.0_DFP
  esd%js = elen / 2.0_DFP
  esd%thickness = 1.0_DFP
  esd%normal = 0.0_DFP
  esd%normal(2, :) = 1.0_DFP
  DO ips = 1, 2
    esd%N(1, ips) = 0.5_DFP * (1.0_DFP - xi(ips))
    esd%N(2, ips) = 0.5_DFP * (1.0_DFP + xi(ips))
  END DO
END SUBROUTINE FacetElement

END PROGRAM main
