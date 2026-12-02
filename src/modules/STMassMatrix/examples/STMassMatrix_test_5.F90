!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Space-time mass matrix with two scalar coefficients
!
! The element is the same as in STMassMatrix_test_1. The coefficients
! are the constants c1 = 2 and c2 = 3, so ans is six times the matrix
! without a coefficient.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: DEL_NONE
USE BaseType, ONLY: DEL_t
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: STElemShapeData_
USE FEVariable_Method, ONLY: ASSIGNMENT(=)
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE STMassMatrix_Method, ONLY: STMassMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: one(1, 1) = 1.0_DFP
INTEGER(I4B), PARAMETER :: t1(4) = [DEL_NONE, DEL_t, DEL_NONE, DEL_t]
INTEGER(I4B), PARAMETER :: t2(4) = [DEL_NONE, DEL_NONE, DEL_t, DEL_t]
CHARACTER(10), PARAMETER :: names(4) = [CHARACTER(10) :: "none, none", &
                                        "t, none", "none, t", "t, t"]
TYPE(STElemShapeData_) :: st(2)
TYPE(FEVariable_) :: c1, c2

CALL MakeST(st)
c1 = NodalVariable(2.0_DFP, Scalar, Constant)
c2 = NodalVariable(3.0_DFP, Scalar, Constant)

! Test 1: all four combinations of term1 and term2
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  INTEGER(I4B) :: icase

  DO icase = 1, 4
    ans = STMassMatrix(test=st, trial=st, term1=t1(icase), &
                       term2=t2(icase), c1=c1, c1rank=Scalar, c2=c2, &
                       c2rank=Scalar)
    CALL CheckAns(ans, one, 6.0_DFP, TimeMat(t1(icase), t2(icase)), &
                  "c1 c2 scalar, "//TRIM(names(icase)))
  END DO
END BLOCK

! Test 2: opt = 2 puts two copies of each (a, b) block on the diagonal
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :), ref(:, :, :, :)
  ref = STMassMatrix(test=st, trial=st, term1=DEL_NONE, term2=DEL_t, &
                     c1=c1, c1rank=Scalar, c2=c2, c2rank=Scalar)
  ans = STMassMatrix(test=st, trial=st, term1=DEL_NONE, term2=DEL_t, &
                     c1=c1, c1rank=Scalar, c2=c2, c2rank=Scalar, opt=2)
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
