!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: ConvectiveMatrix without a coefficient, N on test, dN/dx on trial
!
! M(I, J) = int N_I dN_J/dx_k dx with term1 = DEL_NONE and term2 = DEL_X,
! DEL_Y or DEL_Z. The elements are linear box elements built by hand with
! 2 Gauss points in each direction.

PROGRAM main
USE BaseType, ONLY: DEL_NONE
USE BaseType, ONLY: DEL_X
USE BaseType, ONLY: DEL_Y
USE BaseType, ONLY: ElemShapeData_
USE ConvectiveMatrix_Method, ONLY: ConvectiveMatrix
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: 1D, int N_I dN_J/dx dx = [-1/2, 1/2; -1/2, 1/2] for any length
BLOCK
  TYPE(ElemShapeData_) :: elemsd
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: expected(2, 2)

  CALL BoxElement(1, [3.0_DFP], elemsd)
  expected = RESHAPE([-0.5_DFP, -0.5_DFP, 0.5_DFP, 0.5_DFP], [2, 2])

  ans = ConvectiveMatrix(test=elemsd, trial=elemsd, term1=DEL_NONE, &
                         term2=DEL_X)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 2]), "1D: shape is 2x2")
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "1D: exact values")
END BLOCK

! Test 2: 1D, opt = 2 makes two diagonal copies
BLOCK
  TYPE(ElemShapeData_) :: elemsd
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: expected(2, 2)

  CALL BoxElement(1, [3.0_DFP], elemsd)
  expected = RESHAPE([-0.5_DFP, -0.5_DFP, 0.5_DFP, 0.5_DFP], [2, 2])

  ans = ConvectiveMatrix(test=elemsd, trial=elemsd, term1=DEL_NONE, &
                         term2=DEL_X, opt=2)
  CALL OK(ALL(SHAPE(ans) .EQ. [4, 4]), "1D, opt=2: shape is 4x4")
  CALL OK(MAXVAL(ABS(ans(1:2, 1:2) - expected)) .LT. tol .AND. &
          MAXVAL(ABS(ans(3:4, 3:4) - expected)) .LT. tol, &
          "1D, opt=2: diagonal blocks")
  CALL OK(ALL(ans(1:2, 3:4) .EQ. 0.0_DFP) .AND. &
          ALL(ans(3:4, 1:2) .EQ. 0.0_DFP), &
          "1D, opt=2: off-diagonal blocks are zero")
END BLOCK

! Test 3: 2D, term2 = DEL_Y matches the quadrature sum
BLOCK
  TYPE(ElemShapeData_) :: elemsd
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: expected(4, 4)

  CALL BoxElement(2, [2.0_DFP, 1.0_DFP], elemsd)
  CALL RefMat(elemsd, elemsd, 0, 2, expected)

  ans = ConvectiveMatrix(test=elemsd, trial=elemsd, term1=DEL_NONE, &
                         term2=DEL_Y)
  CALL OK(ALL(SHAPE(ans) .EQ. [4, 4]), "2D: shape is 4x4")
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "2D, DEL_Y: values")
  ! SUM_J dN_J/dy = 0, so every row sums to zero
  CALL OK(MAXVAL(ABS(SUM(ans, dim=2))) .LT. tol, "2D, DEL_Y: row sums")
END BLOCK

CONTAINS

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
SUBROUTINE BoxElement(nsd, h, elemsd)
  INTEGER(I4B), INTENT(IN) :: nsd
  REAL(DFP), INTENT(IN) :: h(:)
  TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
  REAL(DFP) :: gp(2), xi(3), sgn(3), dN(3), N0(3)
  INTEGER(I4B) :: nns, nips, ia, ips, node(3), kk, ii

  gp = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  nns = 2**nsd
  nips = 2**nsd
  elemsd%nsd = nsd
  elemsd%xidim = nsd
  elemsd%nns = nns
  elemsd%nips = nips
  ALLOCATE (elemsd%N(nns, nips), elemsd%dNdXt(nns, nsd, nips), &
            elemsd%ws(nips), elemsd%js(nips), elemsd%thickness(nips))
  elemsd%thickness = 1.0_DFP
  elemsd%ws = 1.0_DFP
  elemsd%js = PRODUCT(h(1:nsd) / 2.0_DFP)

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
      elemsd%N(ia, ips) = PRODUCT(N0(1:nsd))
      DO kk = 1, nsd
        elemsd%dNdXt(ia, kk, ips) = dN(kk) * 2.0_DFP / h(kk)
        DO ii = 1, nsd
          IF (ii .NE. kk) THEN
            elemsd%dNdXt(ia, kk, ips) = elemsd%dNdXt(ia, kk, ips) * N0(ii)
          END IF
        END DO
      END DO
    END DO
  END DO
END SUBROUTINE BoxElement

END PROGRAM main
