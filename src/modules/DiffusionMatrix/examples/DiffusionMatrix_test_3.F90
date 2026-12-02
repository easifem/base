!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: DiffusionMatrix with vector coefficients
!
! The element is a box shaped linear element (Q4) built by hand with
! 2 Gauss points in each direction.
!
! A vector v gives K(I, J) = sum over points of
! w (dN^I/dx_p v_p) (dN^J/dx_q v_q), that is k = v v^T. Two vectors
! v and w give k = v w^T. A scalar rho scales k.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE DiffusionMatrix_Method, ONLY: DiffusionMatrix
USE DiffusionMatrix_Method, ONLY: DiffusionMatrix_
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: hbox(2) = [2.0_DFP, 1.0_DFP]
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: v(2) = [0.6_DFP, -0.3_DFP]
REAL(DFP), PARAMETER :: w(2) = [0.2_DFP, 0.9_DFP]
REAL(DFP), PARAMETER :: rho = 2.5_DFP
TYPE(ElemShapeData_) :: elemsd
TYPE(FEVariable_) :: vvar, wvar, rhovar
REAL(DFP) :: kmat(2, 2, 4), Kvv(4, 4), Kvw(4, 4)
REAL(DFP) :: c1bar(4), c2bar(4)
INTEGER(I4B) :: nrow, ncol, ip

CALL BoxElement(hbox, elemsd)
vvar = QuadratureVariable(v, Vector, Constant)
wvar = QuadratureVariable(w, Vector, Constant)
rhovar = QuadratureVariable(rho, Scalar, Constant)

DO ip = 1, 4
  kmat(:, :, ip) = SPREAD(v, 2, 2) * SPREAD(v, 1, 2)
END DO
CALL RefMatrix(elemsd, kmat, Kvv)
DO ip = 1, 4
  kmat(:, :, ip) = SPREAD(v, 2, 2) * SPREAD(w, 1, 2)
END DO
CALL RefMatrix(elemsd, kmat, Kvw)

! Test 1: DiffusionMatrix with a constant vector
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)

  K = DiffusionMatrix(test=elemsd, trial=elemsd, k=vvar, krank=Vector)
  CALL OK(SIZE(K, 1) .EQ. 4 .AND. SIZE(K, 2) .EQ. 4, &
          "vector: SHAPE of K is [4, 4]")
  CALL OK(MAXVAL(ABS(K - Kvv)) .LE. tol, "vector: K equals the reference")
END BLOCK

! Test 2: DiffusionMatrix_ with a vector at quadrature points
BLOCK
  TYPE(FEVariable_) :: vq
  REAL(DFP) :: K(4, 4), Kref(4, 4), vals(2, 4)

  DO ip = 1, 4
    vals(:, ip) = REAL(ip, DFP) * v + [0.0_DFP, 0.1_DFP]
    kmat(:, :, ip) = SPREAD(vals(:, ip), 2, 2) * SPREAD(vals(:, ip), 1, 2)
  END DO
  CALL RefMatrix(elemsd, kmat, Kref)
  vq = QuadratureVariable(vals, Vector, Space)

  K = 1.0_DFP
  CALL DiffusionMatrix_(test=elemsd, trial=elemsd, k=vq, krank=Vector, &
                        c1bar=c1bar, c2bar=c2bar, ans=K, nrow=nrow, &
                        ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, &
          "quadrature vector: nrow = ncol = 4")
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol, &
          "quadrature vector: K equals the reference")
END BLOCK

! Test 3: scalar c1 and vector c2
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)
  REAL(DFP) :: K2(4, 4)

  K = DiffusionMatrix(test=elemsd, trial=elemsd, c1=rhovar, c2=vvar, &
                      c1rank=Scalar, c2rank=Vector)
  CALL OK(MAXVAL(ABS(K - rho * Kvv)) .LE. tol, &
          "scalar, vector: function equals rho K(v)")

  K2 = 1.0_DFP
  CALL DiffusionMatrix_(test=elemsd, trial=elemsd, c1=rhovar, c2=vvar, &
                        c1rank=Scalar, c2rank=Vector, c1bar=c1bar, &
                        c2bar=c2bar, ans=K2, nrow=nrow, ncol=ncol)
  CALL OK(MAXVAL(ABS(K2 - rho * Kvv)) .LE. tol, &
          "scalar, vector: subroutine equals rho K(v)")
END BLOCK

! Test 4: vector c1 and scalar c2
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)
  REAL(DFP) :: K2(4, 4)

  K = DiffusionMatrix(test=elemsd, trial=elemsd, c1=vvar, c2=rhovar, &
                      c1rank=Vector, c2rank=Scalar)
  CALL OK(MAXVAL(ABS(K - rho * Kvv)) .LE. tol, &
          "vector, scalar: function equals rho K(v)")

  K2 = 1.0_DFP
  CALL DiffusionMatrix_(test=elemsd, trial=elemsd, c1=vvar, c2=rhovar, &
                        c1rank=Vector, c2rank=Scalar, c1bar=c1bar, &
                        c2bar=c2bar, ans=K2, nrow=nrow, ncol=ncol)
  CALL OK(MAXVAL(ABS(K2 - rho * Kvv)) .LE. tol, &
          "vector, scalar: subroutine equals rho K(v)")
END BLOCK

! Test 5: two vectors c1 = v and c2 = w
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)
  REAL(DFP) :: K2(4, 4)

  K = DiffusionMatrix(test=elemsd, trial=elemsd, c1=vvar, c2=wvar, &
                      c1rank=Vector, c2rank=Vector)
  CALL OK(MAXVAL(ABS(K - Kvw)) .LE. tol, &
          "vector, vector: function equals K(v w^T)")

  K2 = 1.0_DFP
  CALL DiffusionMatrix_(test=elemsd, trial=elemsd, c1=vvar, c2=wvar, &
                        c1rank=Vector, c2rank=Vector, c1bar=c1bar, &
                        c2bar=c2bar, ans=K2, nrow=nrow, ncol=ncol)
  CALL OK(MAXVAL(ABS(K2 - Kvw)) .LE. tol, &
          "vector, vector: subroutine equals K(v w^T)")
END BLOCK

CONTAINS

! Reference K(I, J) = sum w dN^I/dx_a kq(a, b) dN^J/dx_b
SUBROUTINE RefMatrix(obj, kq, K)
  TYPE(ElemShapeData_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: kq(:, :, :)
  REAL(DFP), INTENT(OUT) :: K(:, :)
  INTEGER(I4B) :: ips
  REAL(DFP) :: wt

  K = 0.0_DFP
  DO ips = 1, obj%nips
    wt = obj%ws(ips) * obj%js(ips) * obj%thickness(ips)
    K = K + wt * MATMUL(MATMUL(obj%dNdXt(:, :, ips), kq(:, :, ips)), &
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
