!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: DiffusionMatrix with opt = [1] or [2], the vector form
!
! The element is a box shaped linear element (Q4) built by hand with
! 2 Gauss points in each direction.
!
! K has nsd x nsd blocks of size nns x nns. Block (i, j) is at rows
! (i-1)*nns + I and columns (j-1)*nns + J.
!
! - opt = [1]: block (i, j) is sum of w dN^I/dx_i dN^J/dx_j
! - opt = [2]: block (i, j) is sum of w dN^I/dx_j dN^J/dx_i
!
! A scalar k scales K.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE DiffusionMatrix_Method, ONLY: DiffusionMatrix
USE DiffusionMatrix_Method, ONLY: DiffusionMatrix_
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: hbox(2) = [2.0_DFP, 1.0_DFP]
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: kval = 2.5_DFP
TYPE(ElemShapeData_) :: elemsd
TYPE(FEVariable_) :: kvar
REAL(DFP) :: K1ref(8, 8), K2ref(8, 8)
INTEGER(I4B) :: nrow, ncol

CALL BoxElement(hbox, elemsd)
kvar = QuadratureVariable(kval, Scalar, Constant)
CALL RefMatrix(elemsd, .FALSE., K1ref)
CALL RefMatrix(elemsd, .TRUE., K2ref)

! Test 1: DiffusionMatrix with opt = [1]
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)

  K = DiffusionMatrix(test=elemsd, trial=elemsd, opt=[1])
  CALL OK(SIZE(K, 1) .EQ. 8 .AND. SIZE(K, 2) .EQ. 8, &
          "opt=[1]: SHAPE of K is [8, 8]")
  CALL OK(MAXVAL(ABS(K - K1ref)) .LE. tol, &
          "opt=[1]: K equals the reference")
END BLOCK

! Test 2: DiffusionMatrix_ with opt = [2]
BLOCK
  REAL(DFP) :: K(8, 8), mat4(4, 4, 2, 2)

  ! old values of the work array must not enter K
  K = 1.0_DFP
  mat4 = 1.0_DFP
  CALL DiffusionMatrix_(test=elemsd, trial=elemsd, mat4=mat4, opt=[2], &
                        ans=K, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, "opt=[2]: nrow = ncol = 8")
  CALL OK(MAXVAL(ABS(K - K2ref)) .LE. tol, &
          "opt=[2]: K equals the reference")
END BLOCK

! Test 3: DiffusionMatrix with scalar k and opt = [1]
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)

  K = DiffusionMatrix(test=elemsd, trial=elemsd, k=kvar, krank=Scalar, &
                      opt=[1])
  CALL OK(SIZE(K, 1) .EQ. 8 .AND. SIZE(K, 2) .EQ. 8, &
          "k, opt=[1]: SHAPE of K is [8, 8]")
  CALL OK(MAXVAL(ABS(K - kval * K1ref)) .LE. tol, &
          "k, opt=[1]: K equals k times the reference")
END BLOCK

! Test 4: DiffusionMatrix_ with scalar k and opt = [2]
BLOCK
  REAL(DFP) :: K(8, 8), mat4(4, 4, 2, 2)

  ! old values of the work array must not enter K
  K = 1.0_DFP
  mat4 = 1.0_DFP
  CALL DiffusionMatrix_(test=elemsd, trial=elemsd, k=kvar, krank=Scalar, &
                        mat4=mat4, opt=[2], ans=K, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, "k, opt=[2]: nrow = ncol = 8")
  CALL OK(MAXVAL(ABS(K - kval * K2ref)) .LE. tol, &
          "k, opt=[2]: K equals k times the reference")
END BLOCK

CONTAINS

! Reference K in nsd x nsd blocks, see the header
SUBROUTINE RefMatrix(obj, swap, K)
  TYPE(ElemShapeData_), INTENT(IN) :: obj
  LOGICAL(LGT), INTENT(IN) :: swap
  REAL(DFP), INTENT(OUT) :: K(:, :)
  INTEGER(I4B) :: ips, ii, jj, nns, a, b
  REAL(DFP) :: wt

  nns = obj%nns
  K = 0.0_DFP
  DO ips = 1, obj%nips
    wt = obj%ws(ips) * obj%js(ips) * obj%thickness(ips)
    DO jj = 1, obj%nsd
      DO ii = 1, obj%nsd
        a = MERGE(jj, ii, swap)
        b = MERGE(ii, jj, swap)
        K((ii - 1) * nns + 1:ii * nns, (jj - 1) * nns + 1:jj * nns) = &
          K((ii - 1) * nns + 1:ii * nns, (jj - 1) * nns + 1:jj * nns) &
          + wt * SPREAD(obj%dNdXt(:, a, ips), 2, nns) &
          * SPREAD(obj%dNdXt(:, b, ips), 1, nns)
      END DO
    END DO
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
