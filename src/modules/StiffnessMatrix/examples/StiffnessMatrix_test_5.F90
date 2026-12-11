!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: StiffnessMatrix_ with constant Cijkl overwrites old values
!
! The element is a box shaped linear element (Q4) built by hand with
! 2 Gauss points in each direction.
!
! The reference K comes from the (lambda, mu) method.
! The Cijkl method must give the same K for any old values in ans, and
! when the arrays of the element are larger than nns, nsd and nips.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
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

CALL BoxElement(hbox, 0_I4B, elemsd)
Cv = 0.0_DFP
Cv(1, 1) = lambda + 2.0_DFP * mu
Cv(2, 2) = lambda + 2.0_DFP * mu
Cv(1, 2) = lambda
Cv(2, 1) = lambda
Cv(3, 3) = mu
CALL StiffnessMatrix_(test=elemsd, trial=elemsd, lambda=lambda, mu=mu, &
                      ans=Kref, nrow=nrow, ncol=ncol)

! Test 1: old values in ans(1:nrow, 1:ncol) are overwritten
BLOCK
  REAL(DFP) :: K(8, 8)
  INTEGER(I4B) :: icall

  K = 1.0_DFP
  DO icall = 1, 2
    CALL StiffnessMatrix_(test=elemsd, trial=elemsd, Cijkl=Cv, ans=K, &
                          nrow=nrow, ncol=ncol)
  END DO
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "Cijkl_: two calls into the same ans give K")
END BLOCK

! Test 2: values of ans outside the block are not touched
BLOCK
  REAL(DFP) :: K(10, 12)

  K = 5.0_DFP
  CALL StiffnessMatrix_(test=elemsd, trial=elemsd, Cijkl=Cv, ans=K, &
                        nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, "larger ans: nrow = ncol = 8")
  CALL OK(MAXVAL(ABS(K(1:8, 1:8) - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "larger ans: K(1:8, 1:8) is correct")
  CALL OK(ALL(K(9:10, :) .EQ. 5.0_DFP) .AND. &
          ALL(K(:, 9:12) .EQ. 5.0_DFP), &
          "larger ans: rest of ans is not touched")
END BLOCK

! Test 3: element arrays larger than nns and nips
BLOCK
  TYPE(ElemShapeData_) :: bigsd
  REAL(DFP) :: K(8, 8)

  CALL BoxElement(hbox, 2_I4B, bigsd)
  K = 0.0_DFP
  CALL StiffnessMatrix_(test=bigsd, trial=bigsd, Cijkl=Cv, ans=K, &
                        nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 8, &
          "larger element arrays: nrow = ncol = 8")
  CALL OK(MAXVAL(ABS(K - Kref)) .LE. tol * MAXVAL(ABS(Kref)), &
          "larger element arrays: K is correct")
END BLOCK

CONTAINS

! Linear box element [0,h1]x[0,h2] with 2-point Gauss rule.
! The node and point dimensions have npad extra entries.
SUBROUTINE BoxElement(h, npad, obj)
  REAL(DFP), INTENT(IN) :: h(2)
  INTEGER(I4B), INTENT(IN) :: npad
  TYPE(ElemShapeData_), INTENT(INOUT) :: obj
  REAL(DFP) :: gp(2), xi(2), sgn(2), N0(2)
  INTEGER(I4B) :: ia, ips, n

  gp = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  n = 4 + npad
  obj%nsd = 2
  obj%xidim = 2
  obj%nns = 4
  obj%nips = 4
  ALLOCATE (obj%N(n, n), obj%dNdXt(n, 2, n), obj%ws(n), &
            obj%js(n), obj%thickness(n))
  obj%N = 100.0_DFP
  obj%dNdXt = 100.0_DFP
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
