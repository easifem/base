!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: StiffnessMatrix with FEVariable lambda, mu and Cijkl
!
! The element is a box shaped linear element (Q4) built by hand with
! 2 Gauss points in each direction.
!
! The FEVariable methods must give the same K as the methods that take
! plain real values.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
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
REAL(DFP) :: Cv(3, 3), Kref(8, 8)
INTEGER(I4B) :: nrow, ncol

CALL BoxElement(hbox, elemsd)
Cv = 0.0_DFP
Cv(1, 1) = lambda + 2.0_DFP * mu
Cv(2, 2) = lambda + 2.0_DFP * mu
Cv(1, 2) = lambda
Cv(2, 1) = lambda
Cv(3, 3) = mu
CALL StiffnessMatrix_(test=elemsd, trial=elemsd, lambda=lambda, mu=mu, &
                      ans=Kref, nrow=nrow, ncol=ncol)

! Test 1: StiffnessMatrix with a constant matrix FEVariable Cijkl
BLOCK
  TYPE(FEVariable_) :: C
  REAL(DFP), ALLOCATABLE :: K(:, :)

  C = QuadratureVariable(Cv, Matrix, Constant)
  K = StiffnessMatrix(test=elemsd, trial=elemsd, Cijkl=C)
  CALL OK(SIZE(K, 1) .EQ. 8 .AND. SIZE(K, 2) .EQ. 8, &
          "FEVariable Cijkl: SHAPE of K is [8, 8]")
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "FEVariable Cijkl: function equals K(lambda, mu)")
END BLOCK

! Test 2: StiffnessMatrix_ with Cijkl given at quadrature points
BLOCK
  TYPE(FEVariable_) :: C
  REAL(DFP) :: Cq(3, 3, 4), K1(8, 8), K2(8, 8)
  INTEGER(I4B) :: ii

  ! a non-symmetric tangent that changes per quadrature point
  Cq = RESHAPE(COS(REAL([(ii, ii=1, 36)], DFP)), [3, 3, 4])
  C = QuadratureVariable(Cq, Matrix, Space)

  K1 = 1.0_DFP
  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, Cijkl=C, &
                        nrow=nrow, ncol=ncol, ans=K1)
  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, Cijkl=Cq, ans=K2, &
                        nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, &
          "FEVariable Cijkl_: nrow = ncol = 8")
  CALL OK(MAXVAL(ABS(K1 - K2)) .LE. tol * MAXVAL(ABS(K2)), &
          "FEVariable Cijkl_: equals K(Cijkl(:, :, :))")
END BLOCK

! Test 3: lambda and mu as FEVariable, lambda is the Lame parameter
BLOCK
  TYPE(FEVariable_) :: lam, shear
  REAL(DFP), ALLOCATABLE :: K(:, :)
  REAL(DFP) :: K2(8, 8)

  lam = QuadratureVariable(lambda, Scalar, Constant)
  shear = QuadratureVariable(mu, Scalar, Constant)
  K = StiffnessMatrix(test=elemsd, trial=elemsd, lambda=lam, mu=shear, &
                      isLambdaYoungsModulus=.FALSE.)
  CALL OK(SIZE(K, 1) .EQ. 8 .AND. SIZE(K, 2) .EQ. 8, &
          "FEVariable lambda: SHAPE of K is [8, 8]")
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "FEVariable lambda: function equals K(lambda, mu)")

  K2 = 1.0_DFP
  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, lambda=lam, mu=shear, &
                        isLambdaYoungsModulus=.FALSE., ans=K2, &
                        nrow=nrow, ncol=ncol)
  CALL OK(MAXVAL(ABS(K2 - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "FEVariable lambda: subroutine equals K(lambda, mu)")
END BLOCK

! Test 4: lambda holds Young's modulus E = mu (3 lambda + 2 mu) /
! (lambda + mu)
BLOCK
  TYPE(FEVariable_) :: E, shear
  REAL(DFP) :: K(8, 8), Ev

  Ev = mu * (3.0_DFP * lambda + 2.0_DFP * mu) / (lambda + mu)
  E = QuadratureVariable(Ev, Scalar, Constant)
  shear = QuadratureVariable(mu, Scalar, Constant)
  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, lambda=E, mu=shear, &
                        isLambdaYoungsModulus=.TRUE., ans=K, &
                        nrow=nrow, ncol=ncol)
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. 1.0E-10_DFP * MAXVAL(ABS(Kref)), &
          "Young's modulus: K equals K(lambda, mu)")
END BLOCK

! Test 5: lambda and mu as FEVariable at quadrature points
BLOCK
  TYPE(FEVariable_) :: lam, shear
  REAL(DFP) :: K1(8, 8), K2(8, 8), lq(4), mq(4)

  lq = [1.0_DFP, 1.5_DFP, 2.0_DFP, 2.5_DFP]
  mq = [0.5_DFP, 0.6_DFP, 0.8_DFP, 1.1_DFP]
  lam = QuadratureVariable(lq, Scalar, Space)
  shear = QuadratureVariable(mq, Scalar, Space)
  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, lambda=lam, mu=shear, &
                        isLambdaYoungsModulus=.FALSE., ans=K1, &
                        nrow=nrow, ncol=ncol)
  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, lambda=lq, mu=mq, &
                        ans=K2, nrow=nrow, ncol=ncol)
  CALL OK(MAXVAL(ABS(K1 - K2)) .LE. tol * MAXVAL(ABS(K2)), &
          "quadrature FEVariable: equals K(lambda(:), mu(:))")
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
