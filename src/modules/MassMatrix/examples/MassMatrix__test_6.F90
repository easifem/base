!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: MassMatrix_ of a viscous boundary, no allocation
!
! The facet is a linear line element on [0, h] in 2D, built by hand
! with a 2-point Gauss rule. The matrix is
!
! M(I a, J b) = (A n_a n_b + B delta_ab) m(I, J)
!
! with B = sqrt(rho mu), A = sqrt(rho (lambda + 2 mu)) - B and
! m = h/6 [2 1; 1 2].

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MassMatrix_Method, ONLY: MassMatrix_
USE MassMatrix_Method, ONLY: ViscousBoundaryMassMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: h = 2.0_DFP
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ElemShapeData_) :: elemsd
TYPE(FEVariable_) :: lambda, mu, rho
REAL(DFP) :: m(2, 2), ans(5, 6)
INTEGER(I4B) :: nrow, ncol

CALL FacetElement(h, elemsd)
m = h / 6.0_DFP * RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2])
! B = sqrt(4 * 1) = 2, A + B = sqrt(4 * (2 + 2)) = 4
lambda = QuadratureVariable(2.0_DFP, Scalar, Constant)
mu = QuadratureVariable(1.0_DFP, Scalar, Constant)
rho = QuadratureVariable(4.0_DFP, Scalar, Constant)

! Test 1: normal (0, 1), ans is larger than the matrix
ans = -1.0_DFP
CALL MassMatrix_(test=elemsd, trial=elemsd, lambda=lambda, mu=mu, &
                 rho=rho, lambdaRank=Scalar, muRank=Scalar, &
                 rhoRank=Scalar, ans=ans, nrow=nrow, ncol=ncol)
CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "viscous: nrow, ncol")
CALL CheckBlocks("normal (0, 1)", 2.0_DFP, 0.0_DFP, 4.0_DFP)
CALL OK(ALL(ABS(ans(5, :) + 1.0_DFP) .LT. tol) .AND. &
        ALL(ABS(ans(:, 5:6) + 1.0_DFP) .LT. tol), &
        "viscous: rest of ans is not changed")

! Test 2: normal (0.6, 0.8), A = 2 and B = 2, the blocks are coupled
elemsd%normal(1, :) = 0.6_DFP
elemsd%normal(2, :) = 0.8_DFP
CALL MassMatrix_(test=elemsd, trial=elemsd, lambda=lambda, mu=mu, &
                 rho=rho, lambdaRank=Scalar, muRank=Scalar, &
                 rhoRank=Scalar, ans=ans, nrow=nrow, ncol=ncol)
CALL CheckBlocks("normal (0.6, 0.8)", 2.72_DFP, 0.96_DFP, 3.28_DFP)

! Test 3: rho changes in space, the function gives the same matrix
! The values 1 and 9 at the two points give B = 1 and 3
BLOCK
  TYPE(FEVariable_) :: rhoq
  REAL(DFP), ALLOCATABLE :: ans2(:, :)
  REAL(DFP) :: total

  rhoq = QuadratureVariable([1.0_DFP, 9.0_DFP], Scalar, Space)
  CALL MassMatrix_(test=elemsd, trial=elemsd, lambda=lambda, mu=mu, &
                   rho=rhoq, lambdaRank=Scalar, muRank=Scalar, &
                   rhoRank=Scalar, ans=ans, nrow=nrow, ncol=ncol)
  ! sum of block (1, 1) is the integral of 2 sqrt(rho) 0.36 + (1 - 0.36)
  ! times sqrt(rho), that is 1.36 (1 + 3)
  total = SUM(ans(1:2, 1:2))
  CALL OK(ABS(total - 5.44_DFP) .LT. tol, "viscous: rho in space")

  ans2 = ViscousBoundaryMassMatrix(test=elemsd, trial=elemsd, &
                                   lambda=lambda, mu=mu, rho=rhoq, &
                                   lambdaRank=Scalar, muRank=Scalar, &
                                   rhoRank=Scalar)
  CALL OK(ALL(ABS(ans(1:4, 1:4) - ans2) .LT. tol), &
          "viscous: same as ViscousBoundaryMassMatrix")
END BLOCK

CONTAINS

! Blocks of ans are c11 m, c12 m, c12 m and c22 m
SUBROUTINE CheckBlocks(msg, c11, c12, c22)
  CHARACTER(*), INTENT(IN) :: msg
  REAL(DFP), INTENT(IN) :: c11, c12, c22

  CALL OK(ALL(ABS(ans(1:2, 1:2) - c11 * m) .LT. tol), msg//": block 11")
  CALL OK(ALL(ABS(ans(1:2, 3:4) - c12 * m) .LT. tol), msg//": block 12")
  CALL OK(ALL(ABS(ans(3:4, 1:2) - c12 * m) .LT. tol), msg//": block 21")
  CALL OK(ALL(ABS(ans(3:4, 3:4) - c22 * m) .LT. tol), msg//": block 22")
END SUBROUTINE CheckBlocks

! Linear facet [0, elen] x {0} in 2D, 2-point Gauss rule, normal (0, 1)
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
