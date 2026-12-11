!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: DiffusionMatrix function with a scalar and a matrix
!
! The element is a box shaped linear element (Q4) built by hand with
! 2 Gauss points in each direction.
!
! A scalar rho and a matrix B give k = rho B, in either order.
! The result must equal the result of the subroutine DiffusionMatrix_.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE DiffusionMatrix_Method, ONLY: DiffusionMatrix
USE DiffusionMatrix_Method, ONLY: DiffusionMatrix_
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: hbox(2) = [2.0_DFP, 1.0_DFP]
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: rho = 2.5_DFP
REAL(DFP), PARAMETER :: B(2, 2) = RESHAPE([2.0_DFP, 0.3_DFP, 0.5_DFP, &
                                           1.5_DFP], [2, 2])
TYPE(ElemShapeData_) :: elemsd
TYPE(FEVariable_) :: rhovar, Bvar
REAL(DFP) :: Kref(4, 4)
INTEGER(I4B) :: nrow, ncol

CALL BoxElement(hbox, elemsd)
rhovar = QuadratureVariable(rho, Scalar, Constant)
Bvar = QuadratureVariable(B, Matrix, Constant)
CALL DiffusionMatrix_(test=elemsd, trial=elemsd, c1=rhovar, c2=Bvar, &
                      c1rank=Scalar, c2rank=Matrix, ans=Kref, nrow=nrow, &
                      ncol=ncol)

! Test 1: DiffusionMatrix with scalar c1 and matrix c2
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)

  K = DiffusionMatrix(test=elemsd, trial=elemsd, c1=rhovar, c2=Bvar, &
                      c1rank=Scalar, c2rank=Matrix)
  CALL OK(SIZE(K, 1) .EQ. 4 .AND. SIZE(K, 2) .EQ. 4, &
          "scalar, matrix: SHAPE of K is [4, 4]")
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol, &
          "scalar, matrix: function equals subroutine")
END BLOCK

! Test 2: DiffusionMatrix with matrix c1 and scalar c2
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)

  K = DiffusionMatrix(test=elemsd, trial=elemsd, c1=Bvar, c2=rhovar, &
                      c1rank=Matrix, c2rank=Scalar)
  CALL OK(SIZE(K, 1) .EQ. 4 .AND. SIZE(K, 2) .EQ. 4, &
          "matrix, scalar: SHAPE of K is [4, 4]")
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol, &
          "matrix, scalar: function equals subroutine")
END BLOCK

! Test 3: DiffusionMatrix with scalar c1, matrix c2 and opt = 2
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)

  K = DiffusionMatrix(test=elemsd, trial=elemsd, c1=rhovar, c2=Bvar, &
                      c1rank=Scalar, c2rank=Matrix, opt=2)
  CALL OK(SIZE(K, 1) .EQ. 8 .AND. SIZE(K, 2) .EQ. 8, &
          "opt=2: SHAPE of K is [8, 8]")
  CALL OK(MAXVAL(ABS(K(5:8, 5:8) - Kref)) .LE. tol, &
          "opt=2: second diagonal block is K")
END BLOCK

! Test 4: DiffusionMatrix with matrix c1, scalar c2 and opt = 2
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)

  K = DiffusionMatrix(test=elemsd, trial=elemsd, c1=Bvar, c2=rhovar, &
                      c1rank=Matrix, c2rank=Scalar, opt=2)
  CALL OK(SIZE(K, 1) .EQ. 8 .AND. SIZE(K, 2) .EQ. 8, &
          "matrix, scalar, opt=2: SHAPE of K is [8, 8]")
  CALL OK(MAXVAL(ABS(K(1:4, 1:4) - Kref)) .LE. tol .AND. &
          MAXVAL(ABS(K(5:8, 5:8) - Kref)) .LE. tol, &
          "matrix, scalar, opt=2: both diagonal blocks are K")
  CALL OK(MAXVAL(ABS(K(1:4, 5:8))) .LE. tol .AND. &
          MAXVAL(ABS(K(5:8, 1:4))) .LE. tol, &
          "matrix, scalar, opt=2: off-diagonal blocks are zero")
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
