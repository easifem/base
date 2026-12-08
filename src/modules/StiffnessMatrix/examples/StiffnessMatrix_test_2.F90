!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: StiffnessMatrix with constant lambda, mu and constant Cijkl
!
! The element is a box shaped linear element (Q4) built by hand with
! 2 Gauss points in each direction.
!
! The isotropic plane strain tangent in Voigt form [11, 22, 12] is
! [[l+2m, l, 0], [l, l+2m, 0], [0, 0, m]]. With this Cijkl the
! Cijkl methods must give the same K as the (lambda, mu) methods.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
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

! Test 1: StiffnessMatrix(lambda, mu) returns an allocated 8x8 matrix
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)

  K = StiffnessMatrix(test=elemsd, trial=elemsd, lambda=lambda, mu=mu)
  CALL OK(SIZE(K, 1) .EQ. 8 .AND. SIZE(K, 2) .EQ. 8, &
          "lambda, mu: SHAPE of K is [8, 8]")
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "lambda, mu: function equals subroutine")
  CALL OK(MAXVAL(ABS(K - TRANSPOSE(K))) .LE. tol * MAXVAL(ABS(K)), &
          "lambda, mu: K is symmetric")
END BLOCK

! Test 2: rigid body modes are in the null space of K
BLOCK
  REAL(DFP) :: u(8), x(4), y(4)
  INTEGER(I4B) :: ia

  DO ia = 1, 4
    x(ia) = hbox(1) * REAL(MOD(ia - 1, 2), DFP)
    y(ia) = hbox(2) * REAL((ia - 1) / 2, DFP)
  END DO

  u(1:4) = 1.0_DFP
  u(5:8) = 0.0_DFP
  CALL OK(MAXVAL(ABS(MATMUL(Kref, u))) .LE. tol * MAXVAL(ABS(Kref)), &
          "rigid body: translation in x")

  u(1:4) = -y
  u(5:8) = x
  CALL OK(MAXVAL(ABS(MATMUL(Kref, u))) .LE. tol * MAXVAL(ABS(Kref)), &
          "rigid body: rotation")
END BLOCK

! Test 3: StiffnessMatrix(Cijkl) with the isotropic tangent
BLOCK
  REAL(DFP), ALLOCATABLE :: K(:, :)

  K = StiffnessMatrix(test=elemsd, trial=elemsd, Cijkl=Cv)
  CALL OK(SIZE(K, 1) .EQ. 8 .AND. SIZE(K, 2) .EQ. 8, &
          "Cijkl: SHAPE of K is [8, 8]")
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "Cijkl: function equals K(lambda, mu)")
END BLOCK

! Test 4: StiffnessMatrix_(Cijkl) into a zero array
BLOCK
  REAL(DFP) :: K(8, 8)

  K = 0.0_DFP
  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, Cijkl=Cv, ans=K, &
                        nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, "Cijkl_: nrow = ncol = 8")
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "Cijkl_: subroutine equals K(lambda, mu)")
END BLOCK

! Test 5: StiffnessMatrix_(Cijkl) overwrites old values in ans
BLOCK
  REAL(DFP) :: K(8, 8)

  K = 1.0_DFP
  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, Cijkl=Cv, ans=K, &
                        nrow=nrow, ncol=ncol)
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "Cijkl_: old values in ans are overwritten")
END BLOCK

! Test 6: StiffnessMatrix_(lambda, mu) writes in a larger array
BLOCK
  REAL(DFP) :: K(10, 12)

  K = 5.0_DFP
  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, lambda=lambda, mu=mu, &
                        ans=K, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, "larger ans: nrow = ncol = 8")
  CALL OK(MAXVAL(ABS(K(1:8, 1:8) - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "larger ans: K(1:8, 1:8) is correct")
  CALL OK(ALL(K(9:10, :) .EQ. 5.0_DFP), &
          "larger ans: rows after nrow are not touched")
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
