!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: ConvectiveMatrix_ with a vector coefficient c, no allocation
!
! Same matrices as ConvectiveMatrix with a vector c, written into a
! large enough `ans`. Here c is a constant nodal vector. In 2D the test
! and trial elements differ (2 x 1 and 1 x 0.5).

PROGRAM main
USE BaseType, ONLY: DEL_NONE
USE BaseType, ONLY: DEL_X
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: TypeFEVariableConstant
USE BaseType, ONLY: TypeFEVariableVector
USE ConvectiveMatrix_Method, ONLY: ConvectiveMatrix_
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: sentinel = 99.0_DFP
REAL(DFP), PARAMETER :: c2d(2) = [0.7_DFP, -1.2_DFP]
TYPE(ElemShapeData_) :: e1, test2, trial2
REAL(DFP) :: m1d(2, 2)

CALL BoxElement(1, [3.0_DFP], e1)
CALL BoxElement(2, [2.0_DFP, 1.0_DFP], test2)
CALL BoxElement(2, [1.0_DFP, 0.5_DFP], trial2)
! int N_I dN_J/dx dx in 1D
m1d = RESHAPE([-0.5_DFP, -0.5_DFP, 0.5_DFP, 0.5_DFP], [2, 2])

! Test 1: 1D, c = [3], term1 = DEL_NONE and term1 = DEL_X
BLOCK
  TYPE(FEVariable_) :: c
  REAL(DFP) :: ans(6, 6)
  INTEGER(I4B) :: nrow, ncol

  c = NodalVariable([3.0_DFP], TypeFEVariableVector, &
                    TypeFEVariableConstant)

  ans = sentinel
  CALL ConvectiveMatrix_(test=e1, trial=e1, c=c, &
                         crank=TypeFEVariableVector, term1=DEL_NONE, &
                         term2=DEL_X, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "1D, DEL_NONE: nrow, ncol")
  CALL OK(MAXVAL(ABS(ans(1:2, 1:2) - 3.0_DFP * m1d)) .LT. tol, &
          "1D, DEL_NONE: values")
  CALL OK(ALL(ans(3:, :) .EQ. sentinel) .AND. &
          ALL(ans(:, 3:) .EQ. sentinel), &
          "1D, DEL_NONE: rest of ans untouched")

  CALL ConvectiveMatrix_(test=e1, trial=e1, c=c, &
                         crank=TypeFEVariableVector, term1=DEL_X, &
                         term2=DEL_NONE, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(MAXVAL(ABS(ans(1:2, 1:2) - 3.0_DFP * TRANSPOSE(m1d))) .LT. tol, &
          "1D, DEL_X: values")

  CALL ConvectiveMatrix_(test=e1, trial=e1, c=c, &
                         crank=TypeFEVariableVector, term1=DEL_NONE, &
                         term2=DEL_X, opt=2, ans=ans, nrow=nrow, &
                         ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "1D, opt=2: nrow, ncol")
  CALL OK(MAXVAL(ABS(ans(3:4, 3:4) - 3.0_DFP * m1d)) .LT. tol .AND. &
          ALL(ans(1:2, 3:4) .EQ. 0.0_DFP), "1D, opt=2: blocks")
END BLOCK

! Test 2: 2D, c . grad on trial (term1 = DEL_NONE)
BLOCK
  TYPE(FEVariable_) :: c
  REAL(DFP) :: ans(6, 6), kx(4, 4), ky(4, 4)
  INTEGER(I4B) :: nrow, ncol

  c = NodalVariable(c2d, TypeFEVariableVector, TypeFEVariableConstant)
  CALL RefMat(test2, trial2, 0, 1, kx)
  CALL RefMat(test2, trial2, 0, 2, ky)

  CALL ConvectiveMatrix_(test=test2, trial=trial2, c=c, &
                         crank=TypeFEVariableVector, term1=DEL_NONE, &
                         term2=DEL_X, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "2D, DEL_NONE: nrow, ncol")
  CALL OK(MAXVAL(ABS(ans(1:4, 1:4) - c2d(1) * kx - c2d(2) * ky)) &
          .LT. tol, "2D, DEL_NONE: values")
END BLOCK

! Test 3: 2D, c . grad on test (term1 = DEL_X)
BLOCK
  TYPE(FEVariable_) :: c
  REAL(DFP) :: ans(6, 6), kx(4, 4), ky(4, 4)
  INTEGER(I4B) :: nrow, ncol

  c = NodalVariable(c2d, TypeFEVariableVector, TypeFEVariableConstant)
  CALL RefMat(test2, trial2, 1, 0, kx)
  CALL RefMat(test2, trial2, 2, 0, ky)

  CALL ConvectiveMatrix_(test=test2, trial=trial2, c=c, &
                         crank=TypeFEVariableVector, term1=DEL_X, &
                         term2=DEL_NONE, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "2D, DEL_X: nrow, ncol")
  CALL OK(MAXVAL(ABS(ans(1:4, 1:4) - c2d(1) * kx - c2d(2) * ky)) &
          .LT. tol, "2D, DEL_X: values")
END BLOCK

CONTAINS

! K(I, J) = SUM_ips w A_I B_J, A = N or dN/dx_dirA (test),
! B = N or dN/dx_dirB (trial); dir = 0 means N; w from trial
SUBROUTINE RefMat(test, trial, dirA, dirB, K)
  TYPE(ElemShapeData_), INTENT(IN) :: test, trial
  INTEGER(I4B), INTENT(IN) :: dirA, dirB
  REAL(DFP), INTENT(OUT) :: K(:, :)
  REAL(DFP) :: a(test%nns), b(trial%nns), wt
  INTEGER(I4B) :: ips, ii, jj

  K = 0.0_DFP
  DO ips = 1, trial%nips
    wt = trial%ws(ips) * trial%js(ips) * trial%thickness(ips)
    a = test%N(:, ips)
    IF (dirA .GT. 0) a = test%dNdXt(:, dirA, ips)
    b = trial%N(:, ips)
    IF (dirB .GT. 0) b = trial%dNdXt(:, dirB, ips)
    DO jj = 1, trial%nns
      DO ii = 1, test%nns
        K(ii, jj) = K(ii, jj) + wt * a(ii) * b(jj)
      END DO
    END DO
  END DO
END SUBROUTINE RefMat

! Linear box element [0,h1]x[0,h2] with 2-point Gauss rule
SUBROUTINE BoxElement(nsd, h, obj)
  INTEGER(I4B), INTENT(IN) :: nsd
  REAL(DFP), INTENT(IN) :: h(:)
  TYPE(ElemShapeData_), INTENT(INOUT) :: obj
  REAL(DFP) :: gp(2), xi(3), sgn(3), dN(3), N0(3)
  INTEGER(I4B) :: nns, nips, ia, ips, node(3), kk, ii

  gp = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  nns = 2**nsd
  nips = 2**nsd
  obj%nsd = nsd
  obj%xidim = nsd
  obj%nns = nns
  obj%nips = nips
  ALLOCATE (obj%N(nns, nips), obj%dNdXt(nns, nsd, nips), &
            obj%ws(nips), obj%js(nips), obj%thickness(nips))
  obj%thickness = 1.0_DFP
  obj%ws = 1.0_DFP
  obj%js = PRODUCT(h(1:nsd) / 2.0_DFP)

  DO ips = 1, nips
    DO kk = 1, nsd
      xi(kk) = gp(MOD((ips - 1) / 2**(kk - 1), 2) + 1)
    END DO
    DO ia = 1, nns
      DO kk = 1, nsd
        node(kk) = MOD((ia - 1) / 2**(kk - 1), 2)
        sgn(kk) = REAL(2 * node(kk) - 1, DFP)
        N0(kk) = 0.5_DFP * (1.0_DFP + sgn(kk) * xi(kk))
        dN(kk) = 0.5_DFP * sgn(kk)
      END DO
      obj%N(ia, ips) = PRODUCT(N0(1:nsd))
      DO kk = 1, nsd
        obj%dNdXt(ia, kk, ips) = dN(kk) * 2.0_DFP / h(kk)
        DO ii = 1, nsd
          IF (ii .NE. kk) THEN
            obj%dNdXt(ia, kk, ips) = obj%dNdXt(ia, kk, ips) * N0(ii)
          END IF
        END DO
      END DO
    END DO
  END DO
END SUBROUTINE BoxElement

END PROGRAM main
