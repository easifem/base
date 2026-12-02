!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: DiffusionMatrix with one or two scalar coefficients
!
! The element is a box shaped linear element (Q4) built by hand with
! 2 Gauss points in each direction.
!
! K(I, J) = sum over points of w k dN^I/dx_p dN^J/dx_p. With two scalar
! coefficients, k is the product c1 c2.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE DiffusionMatrix_Method, ONLY: DiffusionMatrix
USE DiffusionMatrix_Method, ONLY: DiffusionMatrix_
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: hbox(2) = [2.0_DFP, 1.0_DFP]
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: kq(4) = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
TYPE(ElemShapeData_) :: elemsd
TYPE(FEVariable_) :: kconst, kspace
REAL(DFP) :: K0(4, 4), Kq0(4, 4)
INTEGER(I4B) :: nrow, ncol

CALL BoxElement(hbox, elemsd)
CALL RefMatrix(elemsd, [1.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP], K0)
CALL RefMatrix(elemsd, kq, Kq0)
kconst = QuadratureVariable(2.5_DFP, Scalar, Constant)
kspace = QuadratureVariable(kq, Scalar, Space)

! Test 1: DiffusionMatrix with a constant scalar k
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)

  K = DiffusionMatrix(test=elemsd, trial=elemsd, k=kconst, krank=Scalar)
  CALL OK(SIZE(K, 1) .EQ. 4 .AND. SIZE(K, 2) .EQ. 4, &
          "constant k: SHAPE of K is [4, 4]")
  CALL OK(MAXVAL(ABS(K - 2.5_DFP * K0)) .LE. tol, &
          "constant k: K equals 2.5 times the Laplace matrix")
END BLOCK

! Test 2: DiffusionMatrix_ with k at quadrature points
BLOCK
  REAL(DFP) :: K(4, 4)

  K = 1.0_DFP
  CALL DiffusionMatrix_(test=elemsd, trial=elemsd, k=kspace, &
                        krank=Scalar, ans=K, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "quadrature k: nrow = ncol = 4")
  CALL OK(MAXVAL(ABS(K - Kq0)) .LE. tol, &
          "quadrature k: K equals the reference K")
END BLOCK

! Test 3: DiffusionMatrix with k and opt = 2
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)

  K = DiffusionMatrix(test=elemsd, trial=elemsd, k=kspace, krank=Scalar, &
                      opt=2)
  CALL OK(SIZE(K, 1) .EQ. 8 .AND. SIZE(K, 2) .EQ. 8, &
          "k, opt=2: SHAPE of K is [8, 8]")
  CALL OK(MAXVAL(ABS(K(5:8, 5:8) - Kq0)) .LE. tol, &
          "k, opt=2: second diagonal block is K")
END BLOCK

! Test 4: DiffusionMatrix with two scalars c1 and c2
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)

  K = DiffusionMatrix(test=elemsd, trial=elemsd, c1=kconst, c2=kspace, &
                      c1rank=Scalar, c2rank=Scalar)
  CALL OK(SIZE(K, 1) .EQ. 4 .AND. SIZE(K, 2) .EQ. 4, &
          "c1 c2: SHAPE of K is [4, 4]")
  CALL OK(MAXVAL(ABS(K - 2.5_DFP * Kq0)) .LE. tol, &
          "c1 c2: K equals the reference K")
END BLOCK

! Test 5: DiffusionMatrix_ with two scalars c1 and c2
BLOCK
  REAL(DFP) :: K(4, 4)

  K = 1.0_DFP
  CALL DiffusionMatrix_(test=elemsd, trial=elemsd, c1=kspace, c2=kspace, &
                        c1rank=Scalar, c2rank=Scalar, ans=K, nrow=nrow, &
                        ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "c1 c2_: nrow = ncol = 4")
  CALL RefMatrix(elemsd, kq * kq, Kq0)
  CALL OK(MAXVAL(ABS(K - Kq0)) .LE. tol, &
          "c1 c2_: K equals the reference K")
END BLOCK

CONTAINS

! Reference K(I, J) = sum w s dN^I/dx_p dN^J/dx_p
SUBROUTINE RefMatrix(obj, s, K)
  TYPE(ElemShapeData_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: s(:)
  REAL(DFP), INTENT(OUT) :: K(:, :)
  INTEGER(I4B) :: ips
  REAL(DFP) :: wt

  K = 0.0_DFP
  DO ips = 1, obj%nips
    wt = obj%ws(ips) * obj%js(ips) * obj%thickness(ips) * s(ips)
    K = K + wt * MATMUL(obj%dNdXt(:, :, ips), &
                        TRANSPOSE(obj%dNdXt(:, :, ips)))
  END DO
END SUBROUTINE RefMatrix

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
