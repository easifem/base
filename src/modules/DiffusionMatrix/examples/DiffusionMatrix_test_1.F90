!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: DiffusionMatrix without a coefficient, with and without opt
!
! The element is a box shaped linear element (Q4) built by hand with
! 2 Gauss points in each direction.
!
! K(I, J) = sum over points of w dN^I/dx_k dN^J/dx_k. A constant field
! is in the null space of K. With opt = ncopy, K is repeated ncopy times
! on the diagonal.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE DiffusionMatrix_Method, ONLY: DiffusionMatrix
USE DiffusionMatrix_Method, ONLY: DiffusionMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: hbox(2) = [2.0_DFP, 1.0_DFP]
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ElemShapeData_) :: elemsd
REAL(DFP) :: Kref(4, 4), kq(2, 2, 4)
INTEGER(I4B) :: nrow, ncol, ip

CALL BoxElement(hbox, elemsd)
kq = 0.0_DFP
DO ip = 1, 4
  kq(1, 1, ip) = 1.0_DFP
  kq(2, 2, ip) = 1.0_DFP
END DO
CALL RefMatrix(elemsd, kq, Kref)

! Test 1: DiffusionMatrix returns the 4x4 Laplace matrix
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)

  K = DiffusionMatrix(test=elemsd, trial=elemsd)
  CALL OK(SIZE(K, 1) .EQ. 4 .AND. SIZE(K, 2) .EQ. 4, &
          "function: SHAPE of K is [4, 4]")
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "function: K equals the reference K")
  CALL OK(MAXVAL(ABS(K - TRANSPOSE(K))) .LE. tol, &
          "function: K is symmetric")
  CALL OK(MAXVAL(ABS(SUM(K, dim=2))) .LE. tol, &
          "function: row sums of K are zero")
END BLOCK

! Test 2: DiffusionMatrix_ overwrites old values in ans
BLOCK
  REAL(DFP) :: K(4, 4)

  K = 1.0_DFP
  CALL DiffusionMatrix_(test=elemsd, trial=elemsd, ans=K, nrow=nrow, &
                        ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "subroutine: nrow = ncol = 4")
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "subroutine: K equals the reference K")
END BLOCK

! Test 3: DiffusionMatrix with opt = 2 diagonal copies
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)

  K = DiffusionMatrix(test=elemsd, trial=elemsd, opt=2)
  CALL OK(SIZE(K, 1) .EQ. 8 .AND. SIZE(K, 2) .EQ. 8, &
          "opt=2: SHAPE of K is [8, 8]")
  CALL OK(MAXVAL(ABS(K(1:4, 1:4) - Kref)) .LE. tol, &
          "opt=2: first diagonal block is K")
  CALL OK(MAXVAL(ABS(K(5:8, 5:8) - Kref)) .LE. tol, &
          "opt=2: second diagonal block is K")
  CALL OK(ALL(K(1:4, 5:8) .EQ. 0.0_DFP) .AND. &
          ALL(K(5:8, 1:4) .EQ. 0.0_DFP), "opt=2: off diagonal blocks are 0")
END BLOCK

! Test 4: DiffusionMatrix_ with opt = 3 diagonal copies, old values in
! ans are overwritten
BLOCK
  REAL(DFP) :: K(12, 12)

  K = 1.0_DFP
  CALL DiffusionMatrix_(test=elemsd, trial=elemsd, ans=K, nrow=nrow, &
                        ncol=ncol, opt=3)
  CALL OK(nrow .EQ. 12 .AND. ncol .EQ. 12, "opt=3: nrow = ncol = 12")
  CALL OK(MAXVAL(ABS(K(9:12, 9:12) - Kref)) .LE. tol, &
          "opt=3: third diagonal block is K")
  CALL OK(ALL(K(1:4, 9:12) .EQ. 0.0_DFP), &
          "opt=3: block (1, 3) is 0")
END BLOCK

CONTAINS

! Reference K(I, J) = sum w dN^I/dx_a kmat(a, b) dN^J/dx_b
SUBROUTINE RefMatrix(obj, kmat, K)
  TYPE(ElemShapeData_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: kmat(:, :, :)
  REAL(DFP), INTENT(OUT) :: K(:, :)
  INTEGER(I4B) :: ips
  REAL(DFP) :: wt

  K = 0.0_DFP
  DO ips = 1, obj%nips
    wt = obj%ws(ips) * obj%js(ips) * obj%thickness(ips)
    K = K + wt * MATMUL(MATMUL(obj%dNdXt(:, :, ips), kmat(:, :, ips)), &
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
