!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Space-time mass matrix without a coefficient
!
! The element is linear in space and in time. Two Gauss points are used
! in space and in time, so every integral below is exact. The time
! Jacobian is jt = 1/2, the space Jacobian is 1.
!
! The result is ans(I, J, a, b). It is the product of the space mass
! matrix Ms(I, J) and a time matrix Tm(a, b) that depends on term1 and
! term2.

PROGRAM main
USE BaseType, ONLY: DEL_NONE
USE BaseType, ONLY: DEL_t
USE BaseType, ONLY: STElemShapeData_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE STMassMatrix_Method, ONLY: STMassMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: one(1, 1) = 1.0_DFP
TYPE(STElemShapeData_) :: st(2)

CALL MakeST(st)

! Test 1: no time derivative, ans = Ms(I, J) * int T_a T_b dt
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  ans = STMassMatrix(test=st, trial=st, term1=DEL_NONE, term2=DEL_NONE)
  CALL CheckAns(ans, one, 1.0_DFP, TimeMat(DEL_NONE, DEL_NONE), &
                "DEL_NONE, DEL_NONE")
END BLOCK

! Test 2: time derivative on the test function
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  ans = STMassMatrix(test=st, trial=st, term1=DEL_t, term2=DEL_NONE)
  CALL CheckAns(ans, one, 1.0_DFP, TimeMat(DEL_t, DEL_NONE), &
                "DEL_t, DEL_NONE")
END BLOCK

! Test 3: time derivative on the trial function
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  ans = STMassMatrix(test=st, trial=st, term1=DEL_NONE, term2=DEL_t)
  CALL CheckAns(ans, one, 1.0_DFP, TimeMat(DEL_NONE, DEL_t), &
                "DEL_NONE, DEL_t")
END BLOCK

! Test 4: time derivative on both functions
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  ans = STMassMatrix(test=st, trial=st, term1=DEL_t, term2=DEL_t)
  CALL CheckAns(ans, one, 1.0_DFP, TimeMat(DEL_t, DEL_t), &
                "DEL_t, DEL_t")
END BLOCK

! Test 5: opt = 2 puts two copies of each (a, b) block on the diagonal
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :), ref(:, :, :, :)
  ref = STMassMatrix(test=st, trial=st, term1=DEL_NONE, term2=DEL_NONE)
  ans = STMassMatrix(test=st, trial=st, term1=DEL_NONE, &
                     term2=DEL_NONE, opt=2)
  CALL OK(ALL(SHAPE(ans) .EQ. [4, 4, 2, 2]), "opt=2: shape")
  CALL OK(ALL(ABS(ans(1:2, 1:2, :, :) - ref) .LT. tol) .AND. &
          ALL(ABS(ans(3:4, 3:4, :, :) - ref) .LT. tol), &
          "opt=2: diagonal blocks")
  CALL OK(ALL(ABS(ans(1:2, 3:4, :, :)) .LT. tol) .AND. &
          ALL(ABS(ans(3:4, 1:2, :, :)) .LT. tol), &
          "opt=2: off-diagonal blocks are zero")
END BLOCK

CONTAINS

!> Linear space-time element on [-1, 1] x [0, 1] with 2 x 2 Gauss
! points. obj(ipt) is the shape data at time point ipt.
SUBROUTINE MakeST(obj)
  TYPE(STElemShapeData_), INTENT(INOUT) :: obj(:)
  !! space-time shape data, two time points
  REAL(DFP) :: xi(2), nmat(2, 2)
  INTEGER(I4B) :: ipt, ips

  xi = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  nmat(1, :) = 0.5_DFP * (1.0_DFP - xi)
  nmat(2, :) = 0.5_DFP * (1.0_DFP + xi)
  DO ipt = 1, 2
    obj(ipt)%nsd = 1
    obj(ipt)%xidim = 1
    obj(ipt)%nns = 2
    obj(ipt)%nips = 2
    obj(ipt)%nnt = 2
    obj(ipt)%N = nmat
    obj(ipt)%ws = [1.0_DFP, 1.0_DFP]
    obj(ipt)%js = [1.0_DFP, 1.0_DFP]
    obj(ipt)%thickness = [1.0_DFP, 1.0_DFP]
    obj(ipt)%T = nmat(:, ipt)
    obj(ipt)%dTdTheta = [-0.5_DFP, 0.5_DFP]
    obj(ipt)%wt = 1.0_DFP
    obj(ipt)%jt = 0.5_DFP
    ALLOCATE (obj(ipt)%dNTdt(2, 2, 2))
    DO ips = 1, 2
      obj(ipt)%dNTdt(:, :, ips) = &
        RESHAPE([nmat(:, ips) * obj(ipt)%dTdTheta(1), &
                 nmat(:, ips) * obj(ipt)%dTdTheta(2)], [2, 2]) &
        / obj(ipt)%jt
    END DO
  END DO
END SUBROUTINE MakeST

!> Exact time matrix Tm(a, b) for the element of MakeST
FUNCTION TimeMat(term1, term2) RESULT(tm)
  INTEGER(I4B), INTENT(IN) :: term1
  !! DEL_NONE or DEL_t on the test function
  INTEGER(I4B), INTENT(IN) :: term2
  !! DEL_NONE or DEL_t on the trial function
  REAL(DFP) :: tm(2, 2)
  REAL(DFP) :: dt(2)

  dt = [-0.5_DFP, 0.5_DFP]
  IF (term1 .EQ. DEL_NONE .AND. term2 .EQ. DEL_NONE) THEN
    tm = RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2]) / 6.0_DFP
  ELSE IF (term1 .EQ. DEL_t .AND. term2 .EQ. DEL_NONE) THEN
    tm = SPREAD(dt, 2, 2)
  ELSE IF (term1 .EQ. DEL_NONE .AND. term2 .EQ. DEL_t) THEN
    tm = SPREAD(dt, 1, 2)
  ELSE
    tm = 4.0_DFP * SPREAD(dt, 2, 2) * SPREAD(dt, 1, 2)
  END IF
END FUNCTION TimeMat

!> Checks ans((k-1)*2+I, (l-1)*2+J, a, b) = c Ms(I,J) kmat(k,l) tm(a,b)
SUBROUTINE CheckAns(ans, kmat, c, tm, label)
  REAL(DFP), INTENT(IN) :: ans(:, :, :, :)
  !! result of STMassMatrix
  REAL(DFP), INTENT(IN) :: kmat(:, :)
  !! coefficient block, 1 x 1 for a scalar coefficient
  REAL(DFP), INTENT(IN) :: c
  !! scalar factor
  REAL(DFP), INTENT(IN) :: tm(2, 2)
  !! time matrix
  CHARACTER(*), INTENT(IN) :: label
  !! label of the check
  REAL(DFP) :: ms(2, 2), ref
  INTEGER(I4B) :: ii, jj, k, l, a, b
  LOGICAL(LGT) :: isok

  ms = RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2]) / 3.0_DFP
  isok = ALL(SHAPE(ans) .EQ. [2 * SIZE(kmat, 1), 2 * SIZE(kmat, 2), 2, 2])
  CALL OK(isok, label//": shape")
  IF (.NOT. isok) RETURN
  DO b = 1, 2
    DO a = 1, 2
      DO l = 1, SIZE(kmat, 2)
        DO k = 1, SIZE(kmat, 1)
          DO jj = 1, 2
            DO ii = 1, 2
              ref = c * ms(ii, jj) * kmat(k, l) * tm(a, b)
              isok = isok .AND. ABS(ans((k - 1) * 2 + ii, &
                                        (l - 1) * 2 + jj, a, b) - ref) &
                     .LT. tol
            END DO
          END DO
        END DO
      END DO
    END DO
  END DO
  CALL OK(isok, label//": values")
END SUBROUTINE CheckAns

END PROGRAM main
