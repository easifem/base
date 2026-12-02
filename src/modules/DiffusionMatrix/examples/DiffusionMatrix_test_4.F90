!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: DiffusionMatrix with matrix coefficients
!
! The element is a box shaped linear element (Q4) built by hand with
! 2 Gauss points in each direction.
!
! A matrix k gives K(I, J) = sum over points of
! w dN^I/dx_p k_pq dN^J/dx_q. The other methods reduce to this form:
!
! - scalar rho and matrix B: k = rho B
! - vector v and matrix B: c = v^T B, k = c c^T
! - matrix B and vector v: c = B v, k = c c^T
! - matrix B and matrix C: k = B C

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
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
REAL(DFP), PARAMETER :: rho = 2.5_DFP
REAL(DFP), PARAMETER :: B(2, 2) = RESHAPE([2.0_DFP, 0.3_DFP, 0.5_DFP, &
                                           1.5_DFP], [2, 2])
REAL(DFP), PARAMETER :: C(2, 2) = RESHAPE([1.0_DFP, 0.2_DFP, -0.4_DFP, &
                                           0.8_DFP], [2, 2])
TYPE(ElemShapeData_) :: elemsd
TYPE(FEVariable_) :: vvar, rhovar, Bvar, Cvar
REAL(DFP) :: KB(4, 4), c1bar(4), c2bar(4)
INTEGER(I4B) :: nrow, ncol

CALL BoxElement(hbox, elemsd)
vvar = QuadratureVariable(v, Vector, Constant)
rhovar = QuadratureVariable(rho, Scalar, Constant)
Bvar = QuadratureVariable(B, Matrix, Constant)
Cvar = QuadratureVariable(C, Matrix, Constant)
CALL RefMatrix(elemsd, B, KB)

! Test 1: DiffusionMatrix with a constant matrix k
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)

  K = DiffusionMatrix(test=elemsd, trial=elemsd, k=Bvar, krank=Matrix)
  CALL OK(SIZE(K, 1) .EQ. 4 .AND. SIZE(K, 2) .EQ. 4, &
          "matrix: SHAPE of K is [4, 4]")
  CALL OK(MAXVAL(ABS(K - KB)) .LE. tol, "matrix: K equals the reference")
END BLOCK

! Test 2: DiffusionMatrix_ with a matrix at quadrature points
BLOCK
  TYPE(FEVariable_) :: kq
  REAL(DFP) :: K(4, 4), Kref(4, 4), vals(2, 2, 4)
  INTEGER(I4B) :: ip

  Kref = 0.0_DFP
  DO ip = 1, 4
    vals(:, :, ip) = REAL(ip, DFP) * B
  END DO
  CALL RefMatrix(elemsd, B, Kref, [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP])
  kq = QuadratureVariable(vals, Matrix, Space)

  K = 1.0_DFP
  CALL DiffusionMatrix_(test=elemsd, trial=elemsd, k=kq, krank=Matrix, &
                        ans=K, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, &
          "quadrature matrix: nrow = ncol = 4")
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol, &
          "quadrature matrix: K equals the reference")
END BLOCK

! Test 3: DiffusionMatrix_ with scalar rho and matrix B, and the reverse
BLOCK
  REAL(DFP) :: K(4, 4)

  K = 1.0_DFP
  CALL DiffusionMatrix_(test=elemsd, trial=elemsd, c1=rhovar, c2=Bvar, &
                        c1rank=Scalar, c2rank=Matrix, ans=K, nrow=nrow, &
                        ncol=ncol)
  CALL OK(MAXVAL(ABS(K - rho * KB)) .LE. tol, &
          "scalar, matrix: subroutine equals rho K(B)")

  K = 1.0_DFP
  CALL DiffusionMatrix_(test=elemsd, trial=elemsd, c1=Bvar, c2=rhovar, &
                        c1rank=Matrix, c2rank=Scalar, ans=K, nrow=nrow, &
                        ncol=ncol)
  CALL OK(MAXVAL(ABS(K - rho * KB)) .LE. tol, &
          "matrix, scalar: subroutine equals rho K(B)")
END BLOCK

! Test 4: vector v and matrix B, c = v^T B
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)
  REAL(DFP) :: K2(4, 4), Kref(4, 4), cvec(2)

  cvec = MATMUL(v, B)
  CALL RefMatrix(elemsd, SPREAD(cvec, 2, 2) * SPREAD(cvec, 1, 2), Kref)

  K = DiffusionMatrix(test=elemsd, trial=elemsd, c1=vvar, c2=Bvar, &
                      c1rank=Vector, c2rank=Matrix)
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol, &
          "vector, matrix: function equals the reference")

  K2 = 1.0_DFP
  CALL DiffusionMatrix_(test=elemsd, trial=elemsd, c1=vvar, c2=Bvar, &
                        c1rank=Vector, c2rank=Matrix, c1bar=c1bar, &
                        c2bar=c2bar, ans=K2, nrow=nrow, ncol=ncol)
  CALL OK(MAXVAL(ABS(K2 - Kref)) .LE. tol, &
          "vector, matrix: subroutine equals the reference")
END BLOCK

! Test 5: matrix B and vector v, c = B v
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)
  REAL(DFP) :: K2(4, 4), Kref(4, 4), cvec(2)

  cvec = MATMUL(B, v)
  CALL RefMatrix(elemsd, SPREAD(cvec, 2, 2) * SPREAD(cvec, 1, 2), Kref)

  K = DiffusionMatrix(test=elemsd, trial=elemsd, c1=Bvar, c2=vvar, &
                      c1rank=Matrix, c2rank=Vector)
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol, &
          "matrix, vector: function equals the reference")

  K2 = 1.0_DFP
  CALL DiffusionMatrix_(test=elemsd, trial=elemsd, c1=Bvar, c2=vvar, &
                        c1rank=Matrix, c2rank=Vector, c1bar=c1bar, &
                        c2bar=c2bar, ans=K2, nrow=nrow, ncol=ncol)
  CALL OK(MAXVAL(ABS(K2 - Kref)) .LE. tol, &
          "matrix, vector: subroutine equals the reference")
END BLOCK

! Test 6: two matrices B and C, k = B C
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)
  REAL(DFP) :: K2(4, 4), Kref(4, 4)

  CALL RefMatrix(elemsd, MATMUL(B, C), Kref)

  K = DiffusionMatrix(test=elemsd, trial=elemsd, c1=Bvar, c2=Cvar, &
                      c1rank=Matrix, c2rank=Matrix)
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol, &
          "matrix, matrix: function equals K(B C)")

  K2 = 1.0_DFP
  CALL DiffusionMatrix_(test=elemsd, trial=elemsd, c1=Bvar, c2=Cvar, &
                        c1rank=Matrix, c2rank=Matrix, ans=K2, &
                        nrow=nrow, ncol=ncol)
  CALL OK(MAXVAL(ABS(K2 - Kref)) .LE. tol, &
          "matrix, matrix: subroutine equals K(B C)")
END BLOCK

CONTAINS

! Reference K(I, J) = sum w s dN^I/dx_a kmat(a, b) dN^J/dx_b
! kmat is the same at all points, s (default 1) scales each point
SUBROUTINE RefMatrix(obj, kmat, K, s)
  TYPE(ElemShapeData_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: kmat(:, :)
  REAL(DFP), INTENT(OUT) :: K(:, :)
  REAL(DFP), OPTIONAL, INTENT(IN) :: s(:)
  INTEGER(I4B) :: ips
  REAL(DFP) :: wt

  K = 0.0_DFP
  DO ips = 1, obj%nips
    wt = obj%ws(ips) * obj%js(ips) * obj%thickness(ips)
    IF (PRESENT(s)) wt = wt * s(ips)
    K = K + wt * MATMUL(MATMUL(obj%dNdXt(:, :, ips), kmat), &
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
