!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: FEVariable lambda is the Lame parameter by default
!
! The element is a box shaped linear element (Q4) built by hand with
! 2 Gauss points in each direction.
!
! Without isLambdaYoungsModulus, the FEVariable methods must give the
! same K as the methods that take plain real values.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE StiffnessMatrix_Method, ONLY: StiffnessMatrix
USE StiffnessMatrix_Method, ONLY: StiffnessMatrix_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: lambda = 1.3_DFP
REAL(DFP), PARAMETER :: mu = 0.7_DFP
REAL(DFP), PARAMETER :: hbox(2) = [2.0_DFP, 1.0_DFP]
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ElemShapeData_) :: elemsd
INTEGER(I4B) :: nrow, ncol

CALL BoxElement(hbox, elemsd)

! Test 1: constant lambda and mu
BLOCK
  TYPE(FEVariable_) :: lam, shear
  REAL(DFP), ALLOCATABLE :: K1(:, :)
  REAL(DFP) :: K2(8, 8), Kref(8, 8)

  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, lambda=lambda, &
                        mu=mu, ans=Kref, nrow=nrow, ncol=ncol)
  lam = QuadratureVariable(lambda, Scalar, Constant)
  shear = QuadratureVariable(mu, Scalar, Constant)

  K1 = StiffnessMatrix(test=elemsd, trial=elemsd, lambda=lam, mu=shear)
  CALL OK(MAXVAL(ABS(K1 - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "constant: function equals K(lambda, mu)")

  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, lambda=lam, mu=shear, &
                        ans=K2, nrow=nrow, ncol=ncol)
  CALL OK(MAXVAL(ABS(K2 - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "constant: subroutine equals K(lambda, mu)")
END BLOCK

! Test 2: lambda and mu at quadrature points
BLOCK
  TYPE(FEVariable_) :: lam, shear
  REAL(DFP) :: K1(8, 8), K2(8, 8), lq(4), mq(4)

  lq = [1.0_DFP, 1.5_DFP, 2.0_DFP, 2.5_DFP]
  mq = [0.5_DFP, 0.6_DFP, 0.8_DFP, 1.1_DFP]
  lam = QuadratureVariable(lq, Scalar, Space)
  shear = QuadratureVariable(mq, Scalar, Space)
  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, lambda=lam, mu=shear, &
                        ans=K1, nrow=nrow, ncol=ncol)
  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, lambda=lq, mu=mq, &
                        ans=K2, nrow=nrow, ncol=ncol)
  CALL OK(MAXVAL(ABS(K1 - K2)) .LE. tol * MAXVAL(ABS(K2)), &
          "quadrature: equals K(lambda(:), mu(:))")
END BLOCK

CONTAINS

! Linear box element [0,h1]x[0,h2] with 2-point Gauss rule
SUBROUTINE BoxElement(h, obj)
  REAL(DFP), INTENT(IN) :: h(2)
  TYPE(ElemShapeData_), INTENT(INOUT) :: obj
  REAL(DFP) :: gp(2), xi(2), sgn(2), N0(2)
  INTEGER(I4B) :: ia, ips

  gp = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  obj%nsd = 2
  obj%xidim = 2
  obj%nns = 4
  obj%nips = 4
  ALLOCATE (obj%N(4, 4), obj%dNdXt(4, 2, 4), obj%ws(4), &
            obj%js(4), obj%thickness(4))
  obj%thickness = 1.0_DFP
  obj%ws = 1.0_DFP
  obj%js = PRODUCT(h / 2.0_DFP)

  DO ips = 1, 4
    xi = [gp(MOD(ips - 1, 2) + 1), gp((ips - 1) / 2 + 1)]
    DO ia = 1, 4
      sgn = [REAL(2 * MOD(ia - 1, 2) - 1, DFP), &
             REAL(2 * ((ia - 1) / 2) - 1, DFP)]
      N0 = 0.5_DFP * (1.0_DFP + sgn * xi)
      obj%N(ia, ips) = N0(1) * N0(2)
      obj%dNdXt(ia, 1, ips) = sgn(1) / h(1) * N0(2)
      obj%dNdXt(ia, 2, ips) = sgn(2) / h(2) * N0(1)
    END DO
  END DO
END SUBROUTINE BoxElement

END PROGRAM main
