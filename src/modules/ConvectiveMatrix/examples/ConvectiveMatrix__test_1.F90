!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: ConvectiveMatrix_ without a coefficient, no allocation
!
! ConvectiveMatrix_ writes into a large enough `ans` and returns the used
! size in `nrow` and `ncol`. The values are the same as ConvectiveMatrix.

PROGRAM main
USE BaseType, ONLY: DEL_NONE
USE BaseType, ONLY: DEL_X
USE BaseType, ONLY: DEL_X_ALL
USE BaseType, ONLY: ElemShapeData_
USE ConvectiveMatrix_Method, ONLY: ConvectiveMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: sentinel = 99.0_DFP
TYPE(ElemShapeData_) :: e1, e2
REAL(DFP) :: m1d(2, 2)

! e1: 1D element of length 3, e2: 2D element 2 x 1
CALL BoxElement(1, [3.0_DFP], e1)
CALL BoxElement(2, [2.0_DFP, 1.0_DFP], e2)
! int N_I dN_J/dx dx in 1D
m1d = RESHAPE([-0.5_DFP, -0.5_DFP, 0.5_DFP, 0.5_DFP], [2, 2])

! Test 1: 1D, term1 = DEL_NONE, term2 = DEL_X
BLOCK
  REAL(DFP) :: ans(6, 6)
  INTEGER(I4B) :: nrow, ncol

  ans = sentinel
  CALL ConvectiveMatrix_(test=e1, trial=e1, term1=DEL_NONE, &
                         term2=DEL_X, nrow=nrow, ncol=ncol, ans=ans)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "1D, DEL_NONE, DEL_X: nrow, ncol")
  CALL OK(MAXVAL(ABS(ans(1:2, 1:2) - m1d)) .LT. tol, &
          "1D, DEL_NONE, DEL_X: values")
  CALL OK(ALL(ans(3:, :) .EQ. sentinel) .AND. &
          ALL(ans(:, 3:) .EQ. sentinel), &
          "1D, DEL_NONE, DEL_X: rest of ans untouched")
END BLOCK

! Test 2: 1D, opt = 2 makes two diagonal copies
BLOCK
  REAL(DFP) :: ans(6, 6)
  INTEGER(I4B) :: nrow, ncol

  ans = sentinel
  CALL ConvectiveMatrix_(test=e1, trial=e1, term1=DEL_NONE, &
                         term2=DEL_X, nrow=nrow, ncol=ncol, opt=2, &
                         ans=ans)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "1D, opt=2: nrow, ncol")
  CALL OK(MAXVAL(ABS(ans(1:2, 1:2) - m1d)) .LT. tol .AND. &
          MAXVAL(ABS(ans(3:4, 3:4) - m1d)) .LT. tol, &
          "1D, opt=2: diagonal blocks")
  CALL OK(ALL(ans(1:2, 3:4) .EQ. 0.0_DFP) .AND. &
          ALL(ans(3:4, 1:2) .EQ. 0.0_DFP), &
          "1D, opt=2: off-diagonal blocks are zero")
END BLOCK

! Test 3: 1D, term1 = DEL_X, term2 = DEL_NONE gives the transpose
BLOCK
  REAL(DFP) :: ans(6, 6)
  INTEGER(I4B) :: nrow, ncol

  ans = sentinel
  CALL ConvectiveMatrix_(test=e1, trial=e1, term1=DEL_X, &
                         term2=DEL_NONE, nrow=nrow, ncol=ncol, ans=ans)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "1D, DEL_X, DEL_NONE: nrow, ncol")
  CALL OK(MAXVAL(ABS(ans(1:2, 1:2) - TRANSPOSE(m1d))) .LT. tol, &
          "1D, DEL_X, DEL_NONE: values")
END BLOCK

! Test 4: 2D, term1 = DEL_NONE, term2 = DEL_X_ALL, opt = 1
BLOCK
  REAL(DFP) :: ans(10, 10), expected(8, 4)
  INTEGER(I4B) :: nrow, ncol

  CALL AllBlocks(e2, e2, 2, 1, expected)
  CALL ConvectiveMatrix_(test=e2, trial=e2, term1=DEL_NONE, &
                         term2=DEL_X_ALL, nrow=nrow, ncol=ncol, opt=1, &
                         ans=ans)
  CALL OK(nrow .EQ. 8 .AND. ncol .EQ. 4, &
          "2D, DEL_NONE, DEL_X_ALL, opt=1: nrow, ncol")
  CALL OK(MAXVAL(ABS(ans(1:8, 1:4) - expected)) .LT. tol, &
          "2D, DEL_NONE, DEL_X_ALL, opt=1: values")
END BLOCK

! Test 5: 2D, term1 = DEL_X_ALL, term2 = DEL_NONE, opt = 2
BLOCK
  REAL(DFP) :: ans(10, 10), expected(4, 8)
  INTEGER(I4B) :: nrow, ncol

  CALL AllBlocks(e2, e2, 1, 2, expected)
  CALL ConvectiveMatrix_(test=e2, trial=e2, term1=DEL_X_ALL, &
                         term2=DEL_NONE, nrow=nrow, ncol=ncol, opt=2, &
                         ans=ans)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 8, &
          "2D, DEL_X_ALL, DEL_NONE, opt=2: nrow, ncol")
  CALL OK(MAXVAL(ABS(ans(1:4, 1:8) - expected)) .LT. tol, &
          "2D, DEL_X_ALL, DEL_NONE, opt=2: values")
END BLOCK

CONTAINS

! Blocks for DEL_X_ALL. side = 1: derivative on test, side = 2: on trial.
! opt = 1: block k at rows (k-1)*nns+1:k*nns, else at those columns.
SUBROUTINE AllBlocks(test, trial, side, opt, K)
  TYPE(ElemShapeData_), INTENT(IN) :: test, trial
  INTEGER(I4B), INTENT(IN) :: side, opt
  REAL(DFP), INTENT(OUT) :: K(:, :)
  REAL(DFP) :: blk(test%nns, trial%nns)
  INTEGER(I4B) :: kk, n1, n2

  n1 = test%nns
  n2 = trial%nns
  DO kk = 1, trial%nsd
    IF (side .EQ. 1) THEN
      CALL RefMat(test, trial, kk, 0, blk)
    ELSE
      CALL RefMat(test, trial, 0, kk, blk)
    END IF
    IF (opt .EQ. 1) THEN
      K((kk - 1) * n1 + 1:kk * n1, 1:n2) = blk
    ELSE
      K(1:n1, (kk - 1) * n2 + 1:kk * n2) = blk
    END IF
  END DO
END SUBROUTINE AllBlocks

! K(I, J) = SUM_ips w A_I B_J, A = N or dN/dx_dirA (test),
! B = N or dN/dx_dirB (trial); dir = 0 means N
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
