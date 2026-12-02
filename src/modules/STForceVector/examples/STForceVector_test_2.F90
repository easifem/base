!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: Space-time force vector with scalar coefficients
!
! The element is the same as in STForceVector_test_1. The coefficients
! are the constants c = 2 (one coefficient) and c1 = 2, c2 = 3 (two
! coefficients). So ans is the result without a coefficient times 2,
! or times 6.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: DEL_NONE
USE BaseType, ONLY: DEL_t
USE BaseType, ONLY: DEL_X
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: STElemShapeData_
USE FEVariable_Method, ONLY: ASSIGNMENT(=)
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE STForceVector_Method, ONLY: STForceVector
USE STForceVector_Method, ONLY: STForceVector_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: terms(3) = [DEL_NONE, DEL_t, DEL_X]
CHARACTER(4), PARAMETER :: names(3) = [CHARACTER(4) :: "none", "t", "x"]
TYPE(STElemShapeData_) :: st(2)
TYPE(FEVariable_) :: c, c1, c2

CALL MakeST(st)
c = NodalVariable(2.0_DFP, Scalar, Constant)
c1 = NodalVariable(2.0_DFP, Scalar, Constant)
c2 = NodalVariable(3.0_DFP, Scalar, Constant)

! Test 1: STForceVector(test, c, crank)
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = STForceVector(test=st, c=c, crank=Scalar)
  CALL CheckMat(ans, 2.0_DFP * RefF(DEL_NONE), "STForceVector(c)")
END BLOCK

! Test 2: STForceVector_(test, c, crank) with scale and addContribution
BLOCK
  REAL(DFP) :: ans(3, 3)
  INTEGER(I4B) :: nrow, ncol
  ans = 1.0_DFP
  CALL STForceVector_(test=st, c=c, crank=Scalar, ans=ans, nrow=nrow, &
                      ncol=ncol, scale=0.5_DFP, addContribution=.TRUE.)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "STForceVector_(c): nrow, ncol")
  CALL CheckMat(ans(1:2, 1:2), 1.0_DFP + RefF(DEL_NONE), &
                "STForceVector_(c): scale, addContribution")
END BLOCK

! Test 3: STForceVector(test, term1, c, crank) for term1 = none, t, x
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(terms)
    ans = STForceVector(test=st, term1=terms(ii), c=c, crank=Scalar)
    CALL CheckMat(ans, 2.0_DFP * RefF(terms(ii)), &
                  "STForceVector(term1="//TRIM(names(ii))//", c)")
  END DO
END BLOCK

! Test 4: STForceVector_(test, term1, c, crank)
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol, ii
  DO ii = 1, SIZE(terms)
    CALL STForceVector_(test=st, term1=terms(ii), c=c, crank=Scalar, &
                        ans=ans, nrow=nrow, ncol=ncol)
    CALL CheckMat(ans, 2.0_DFP * RefF(terms(ii)), &
                  "STForceVector_(term1="//TRIM(names(ii))//", c)")
  END DO
END BLOCK

! Test 5: STForceVector(test, c1, c1rank, c2, c2rank)
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = STForceVector(test=st, c1=c1, c1rank=Scalar, c2=c2, &
                      c2rank=Scalar)
  CALL CheckMat(ans, 6.0_DFP * RefF(DEL_NONE), "STForceVector(c1, c2)")
END BLOCK

! Test 6: STForceVector_(test, c1, c1rank, c2, c2rank)
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol
  CALL STForceVector_(test=st, c1=c1, c1rank=Scalar, c2=c2, &
                      c2rank=Scalar, ans=ans, nrow=nrow, ncol=ncol, &
                      scale=2.0_DFP)
  CALL CheckMat(ans, 12.0_DFP * RefF(DEL_NONE), &
                "STForceVector_(c1, c2): scale")
END BLOCK

! Test 7: STForceVector(test, term1, c1, c1rank, c2, c2rank)
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(terms)
    ans = STForceVector(test=st, term1=terms(ii), c1=c1, c1rank=Scalar, &
                        c2=c2, c2rank=Scalar)
    CALL CheckMat(ans, 6.0_DFP * RefF(terms(ii)), &
                  "STForceVector(term1="//TRIM(names(ii))//", c1, c2)")
  END DO
END BLOCK

! Test 8: STForceVector_(test, term1, c1, c1rank, c2, c2rank)
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol, ii
  DO ii = 1, SIZE(terms)
    ans = 1.0_DFP
    CALL STForceVector_(test=st, term1=terms(ii), c1=c1, c1rank=Scalar, &
                        c2=c2, c2rank=Scalar, ans=ans, nrow=nrow, &
                        ncol=ncol, addContribution=.TRUE.)
    CALL CheckMat(ans, 1.0_DFP + 6.0_DFP * RefF(terms(ii)), &
                  "STForceVector_(term1="//TRIM(names(ii))//", c1, c2)")
  END DO
END BLOCK

CONTAINS

!> Linear space-time element on [-1, 1] x [0, 1] with 2 x 2 Gauss
! points. obj(ipt) is the shape data at time point ipt.
SUBROUTINE MakeST(obj)
  TYPE(STElemShapeData_), INTENT(INOUT) :: obj(:)
  !! space-time shape data, two time points
  REAL(DFP) :: xi(2), nmat(2, 2), dndx(2)
  INTEGER(I4B) :: ipt, ips, a

  xi = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  nmat(1, :) = 0.5_DFP * (1.0_DFP - xi)
  nmat(2, :) = 0.5_DFP * (1.0_DFP + xi)
  dndx = [-0.5_DFP, 0.5_DFP]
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
    ALLOCATE (obj(ipt)%dNTdt(2, 2, 2), obj(ipt)%dNTdXt(2, 2, 1, 2))
    DO ips = 1, 2
      DO a = 1, 2
        obj(ipt)%dNTdt(:, a, ips) = nmat(:, ips) &
                                    * obj(ipt)%dTdTheta(a) / obj(ipt)%jt
        obj(ipt)%dNTdXt(:, a, 1, ips) = dndx * obj(ipt)%T(a)
      END DO
    END DO
  END DO
END SUBROUTINE MakeST

!> Exact force vector ans(I, a) = s(I) * t(a) for the element of MakeST
FUNCTION RefF(term1) RESULT(f)
  INTEGER(I4B), INTENT(IN) :: term1
  !! DEL_NONE, DEL_t or DEL_X
  REAL(DFP) :: f(2, 2)
  REAL(DFP) :: s(2), t(2)

  s = [1.0_DFP, 1.0_DFP]
  t = [0.5_DFP, 0.5_DFP]
  IF (term1 .EQ. DEL_t) t = [-1.0_DFP, 1.0_DFP]
  IF (term1 .EQ. DEL_X) s = [-1.0_DFP, 1.0_DFP]
  f = SPREAD(s, 2, 2) * SPREAD(t, 1, 2)
END FUNCTION RefF

!> Checks shape and values of a 2D result
SUBROUTINE CheckMat(ans, ref, label)
  REAL(DFP), INTENT(IN) :: ans(:, :)
  !! computed result
  REAL(DFP), INTENT(IN) :: ref(:, :)
  !! expected result
  CHARACTER(*), INTENT(IN) :: label
  !! label of the check
  LOGICAL(LGT) :: isok

  isok = ALL(SHAPE(ans) .EQ. SHAPE(ref))
  IF (isok) isok = ALL(ABS(ans - ref) .LT. tol)
  CALL OK(isok, label)
END SUBROUTINE CheckMat

END PROGRAM main
