!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: STConvectiveMatrix without a coefficient, one space derivative
!
! The space-time element is linear in space on [0, h] and linear in time
! on [0, dt], with 2 Gauss points in space and in time. It is built by
! hand. ans(I, J, a, b) is then a product of a space and a time matrix:
!
! - Mx(I, J) = int N_I dN_J/dx dx = [-1/2, 1/2; -1/2, 1/2]
! - MT(a, b) = int T_a T_b dt = dt/6 [2, 1; 1, 2]
! - Ct(a, b) = int dT_a/dt T_b dt = [-1/2, -1/2; 1/2, 1/2]

PROGRAM main
USE BaseType, ONLY: DEL_NONE
USE BaseType, ONLY: DEL_t
USE BaseType, ONLY: DEL_X
USE BaseType, ONLY: STElemShapeData_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE STConvectiveMatrix_Method, ONLY: STConvectiveMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: h = 3.0_DFP, dt = 0.4_DFP
TYPE(STElemShapeData_), ALLOCATABLE :: st(:)
REAL(DFP) :: Mx(2, 2), MT(2, 2), Ct(2, 2)

CALL STLine(h, dt, st)
Mx = RESHAPE([-0.5_DFP, -0.5_DFP, 0.5_DFP, 0.5_DFP], [2, 2])
MT = dt / 6.0_DFP * RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2])
Ct = RESHAPE([-0.5_DFP, 0.5_DFP, -0.5_DFP, 0.5_DFP], [2, 2])

! Test 1: term1 = DEL_NONE, term2 = DEL_X gives Mx(I, J) MT(a, b)
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STConvectiveMatrix(test=st, trial=st, term1=DEL_NONE, term2=DEL_X)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 2, 2, 2]), "DEL_NONE, DEL_X: shape")
  CALL OK(MAXVAL(ABS(ans - Kron4(Mx, MT))) .LT. tol, &
          "DEL_NONE, DEL_X: values")
END BLOCK

! Test 2: term1 = DEL_X, term2 = DEL_NONE gives Mx(J, I) MT(a, b)
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STConvectiveMatrix(test=st, trial=st, term1=DEL_X, term2=DEL_NONE)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 2, 2, 2]), "DEL_X, DEL_NONE: shape")
  CALL OK(MAXVAL(ABS(ans - Kron4(TRANSPOSE(Mx), MT))) .LT. tol, &
          "DEL_X, DEL_NONE: values")
END BLOCK

! Test 3: term1 = DEL_t, term2 = DEL_X gives Mx(I, J) Ct(a, b)
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STConvectiveMatrix(test=st, trial=st, term1=DEL_t, term2=DEL_X)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 2, 2, 2]), "DEL_t, DEL_X: shape")
  CALL OK(MAXVAL(ABS(ans - Kron4(Mx, Ct))) .LT. tol, &
          "DEL_t, DEL_X: values")
END BLOCK

! Test 4: term1 = DEL_X, term2 = DEL_t gives Mx(J, I) Ct(b, a)
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STConvectiveMatrix(test=st, trial=st, term1=DEL_X, term2=DEL_t)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 2, 2, 2]), "DEL_X, DEL_t: shape")
  CALL OK(MAXVAL(ABS(ans - Kron4(TRANSPOSE(Mx), TRANSPOSE(Ct)))) &
          .LT. tol, "DEL_X, DEL_t: values")
END BLOCK

! Test 5: opt = 2 makes two diagonal copies in the space indices
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  REAL(DFP) :: base(2, 2, 2, 2)

  base = Kron4(Mx, MT)
  ans = STConvectiveMatrix(test=st, trial=st, term1=DEL_NONE, &
                           term2=DEL_X, opt=2)
  CALL OK(ALL(SHAPE(ans) .EQ. [4, 4, 2, 2]), "opt=2: shape")
  CALL OK(MAXVAL(ABS(ans(1:2, 1:2, :, :) - base)) .LT. tol .AND. &
          MAXVAL(ABS(ans(3:4, 3:4, :, :) - base)) .LT. tol, &
          "opt=2: diagonal blocks")
  CALL OK(ALL(ans(1:2, 3:4, :, :) .EQ. 0.0_DFP) .AND. &
          ALL(ans(3:4, 1:2, :, :) .EQ. 0.0_DFP), &
          "opt=2: off-diagonal blocks are zero")
END BLOCK

CONTAINS

! E(I, J, a, b) = S(I, J) Tm(a, b)
FUNCTION Kron4(S, Tm) RESULT(E)
  REAL(DFP), INTENT(IN) :: S(:, :), Tm(:, :)
  REAL(DFP) :: E(SIZE(S, 1), SIZE(S, 2), SIZE(Tm, 1), SIZE(Tm, 2))
  INTEGER(I4B) :: a, b

  DO b = 1, SIZE(Tm, 2)
    DO a = 1, SIZE(Tm, 1)
      E(:, :, a, b) = S * Tm(a, b)
    END DO
  END DO
END FUNCTION Kron4

! Linear space-time element [0, hx] x [0, ht], 2 Gauss points in space
! and in time. obj(ipt) holds the data at time point ipt.
SUBROUTINE STLine(hx, ht, obj)
  REAL(DFP), INTENT(IN) :: hx, ht
  TYPE(STElemShapeData_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
  REAL(DFP) :: gp(2), tau, xi
  INTEGER(I4B) :: ipt, ips, ia

  gp = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  ALLOCATE (obj(2))
  DO ipt = 1, 2
    tau = gp(ipt)
    obj(ipt)%nsd = 1
    obj(ipt)%xidim = 1
    obj(ipt)%nns = 2
    obj(ipt)%nips = 2
    obj(ipt)%nnt = 2
    obj(ipt)%wt = 1.0_DFP
    obj(ipt)%jt = ht / 2.0_DFP
    obj(ipt)%T = [0.5_DFP * (1.0_DFP - tau), 0.5_DFP * (1.0_DFP + tau)]
    obj(ipt)%dTdTheta = [-0.5_DFP, 0.5_DFP]
    ALLOCATE (obj(ipt)%N(2, 2), obj(ipt)%dNdXt(2, 1, 2), &
              obj(ipt)%ws(2), obj(ipt)%js(2), obj(ipt)%thickness(2), &
              obj(ipt)%dNTdt(2, 2, 2), obj(ipt)%dNTdXt(2, 2, 1, 2))
    obj(ipt)%ws = 1.0_DFP
    obj(ipt)%js = hx / 2.0_DFP
    obj(ipt)%thickness = 1.0_DFP
    DO ips = 1, 2
      xi = gp(ips)
      obj(ipt)%N(:, ips) = [0.5_DFP * (1.0_DFP - xi), &
                            0.5_DFP * (1.0_DFP + xi)]
      obj(ipt)%dNdXt(:, 1, ips) = [-1.0_DFP, 1.0_DFP] / hx
      DO ia = 1, 2
        obj(ipt)%dNTdt(:, ia, ips) = obj(ipt)%N(:, ips) &
                                     * obj(ipt)%dTdTheta(ia) * 2.0_DFP / ht
        obj(ipt)%dNTdXt(:, ia, 1, ips) = obj(ipt)%dNdXt(:, 1, ips) &
                                         * obj(ipt)%T(ia)
      END DO
    END DO
  END DO
END SUBROUTINE STLine

END PROGRAM main
