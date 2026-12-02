!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: StiffnessMatrix with lambda and mu at quadrature points
!
! The element is a box shaped linear element (Q4) built by hand with
! 2 Gauss points in each direction.
!
! lambda(ips) and mu(ips) change from point to point. The reference K
! comes from StiffnessMatrix_ with the isotropic Voigt tangent at each
! quadrature point.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE StiffnessMatrix_Method, ONLY: StiffnessMatrix
USE StiffnessMatrix_Method, ONLY: StiffnessMatrix_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: hbox(2) = [2.0_DFP, 1.0_DFP]
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ElemShapeData_) :: elemsd
REAL(DFP) :: lambda(4), mu(4), Cq(3, 3, 4), Kref(8, 8)
INTEGER(I4B) :: nrow, ncol, ip

CALL BoxElement(hbox, elemsd)
lambda = [1.0_DFP, 1.5_DFP, 2.0_DFP, 2.5_DFP]
mu = [0.5_DFP, 0.6_DFP, 0.8_DFP, 1.1_DFP]
Cq = 0.0_DFP
DO ip = 1, 4
  Cq(1, 1, ip) = lambda(ip) + 2.0_DFP * mu(ip)
  Cq(2, 2, ip) = lambda(ip) + 2.0_DFP * mu(ip)
  Cq(1, 2, ip) = lambda(ip)
  Cq(2, 1, ip) = lambda(ip)
  Cq(3, 3, ip) = mu(ip)
END DO
CALL StiffnessMatrix_(test=elemsd, trial=elemsd, Cijkl=Cq, ans=Kref, &
                      nrow=nrow, ncol=ncol)

! Test 1: StiffnessMatrix(lambda(:), mu(:)) returns an allocated matrix
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)

  K = StiffnessMatrix(test=elemsd, trial=elemsd, lambda=lambda, mu=mu)
  CALL OK(SIZE(K, 1) .EQ. 8 .AND. SIZE(K, 2) .EQ. 8, &
          "function: SHAPE of K is [8, 8]")
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "function: K equals the reference K")
END BLOCK

! Test 2: StiffnessMatrix_(lambda(:), mu(:)) without tempMat
BLOCK
  REAL(DFP) :: K(8, 8)

  K = 1.0_DFP
  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, lambda=lambda, mu=mu, &
                        ans=K, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, "no tempMat: nrow = ncol = 8")
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "no tempMat: K equals the reference K")
END BLOCK

! Test 3: StiffnessMatrix_(lambda(:), mu(:)) with tempMat of nns x nns
BLOCK
  REAL(DFP) :: K(8, 8), tempMat(4, 4)

  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, lambda=lambda, mu=mu, &
                        tempMat=tempMat, ans=K, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, "tempMat: nrow = ncol = 8")
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "tempMat: K equals the reference K")
END BLOCK

! Test 4: constant values at all points equal StiffnessMatrix(lambda, mu)
BLOCK
  REAL(DFP) :: K1(8, 8), K2(8, 8), l4(4), m4(4)

  l4 = 1.3_DFP
  m4 = 0.7_DFP
  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, lambda=l4, mu=m4, &
                        ans=K1, nrow=nrow, ncol=ncol)
  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, lambda=1.3_DFP, &
                        mu=0.7_DFP, ans=K2, nrow=nrow, ncol=ncol)
  CALL OK(MAXVAL(ABS(K1 - K2)) .LE. tol * MAXVAL(ABS(K2)), &
          "constant values: K(lambda(:), mu(:)) equals K(lambda, mu)")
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
