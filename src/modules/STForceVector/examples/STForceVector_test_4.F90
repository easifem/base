!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: Space-time force vector with a matrix coefficient
!
! The element is the same as in STForceVector_test_1. The matrix
! coefficient is the constant k = [[1, 2], [3, 4]]. The scalar
! coefficient is the constant c1 = 2.
!
! The result is ans(i, j, I, a) = k(i, j) * f(I, a), where f is the
! result without a coefficient (times c1 when c1 is given).

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: DEL_NONE
USE BaseType, ONLY: DEL_t
USE BaseType, ONLY: DEL_X
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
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
REAL(DFP), PARAMETER :: kk(2, 2) = RESHAPE([1.0_DFP, 3.0_DFP, &
                                            2.0_DFP, 4.0_DFP], [2, 2])
INTEGER(I4B), PARAMETER :: terms(3) = [DEL_NONE, DEL_t, DEL_X]
CHARACTER(4), PARAMETER :: names(3) = [CHARACTER(4) :: "none", "t", "x"]
TYPE(STElemShapeData_) :: st(2)
TYPE(FEVariable_) :: c, c1

CALL MakeST(st)
c = NodalVariable(kk, Matrix, Constant)
c1 = NodalVariable(2.0_DFP, Scalar, Constant)

! Test 1: STForceVector(test, c, crank)
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  ans = STForceVector(test=st, c=c, crank=Matrix)
  CALL CheckMtx(ans, kk, RefF(DEL_NONE), "STForceVector(c)")
END BLOCK

! Test 2: STForceVector_(test, c, crank) returns dim1 to dim4
BLOCK
  REAL(DFP) :: ans(3, 3, 3, 3)
  INTEGER(I4B) :: dim1, dim2, dim3, dim4
  CALL STForceVector_(test=st, c=c, crank=Matrix, ans=ans, dim1=dim1, &
                      dim2=dim2, dim3=dim3, dim4=dim4, scale=2.0_DFP)
  CALL OK(ALL([dim1, dim2, dim3, dim4] .EQ. 2), &
          "STForceVector_(c): dim1 to dim4")
  CALL CheckMtx(ans(1:2, 1:2, 1:2, 1:2), 2.0_DFP * kk, RefF(DEL_NONE), &
                "STForceVector_(c): scale")
END BLOCK

! Test 3: STForceVector(test, term1, c, crank) for term1 = none, t, x
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(terms)
    ans = STForceVector(test=st, term1=terms(ii), c=c, crank=Matrix)
    CALL CheckMtx(ans, kk, RefF(terms(ii)), &
                  "STForceVector(term1="//TRIM(names(ii))//", c)")
  END DO
END BLOCK

! Test 4: STForceVector_(test, term1, c, crank) with addContribution
BLOCK
  REAL(DFP) :: ans(2, 2, 2, 2)
  INTEGER(I4B) :: dim1, dim2, dim3, dim4, ii
  DO ii = 1, SIZE(terms)
    ans = 1.0_DFP
    CALL STForceVector_(test=st, term1=terms(ii), c=c, crank=Matrix, &
                        ans=ans, dim1=dim1, dim2=dim2, dim3=dim3, &
                        dim4=dim4, addContribution=.TRUE.)
    ans = ans - 1.0_DFP
    CALL CheckMtx(ans, kk, RefF(terms(ii)), &
                  "STForceVector_(term1="//TRIM(names(ii))//", c)")
  END DO
END BLOCK

! Test 5: STForceVector(test, c1, c1rank, c2, c2rank), c1 scalar,
! c2 matrix
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  ans = STForceVector(test=st, c1=c1, c1rank=Scalar, c2=c, &
                      c2rank=Matrix)
  CALL CheckMtx(ans, 2.0_DFP * kk, RefF(DEL_NONE), &
                "STForceVector(c1, c2)")
END BLOCK

! Test 6: STForceVector_(test, c1, c1rank, c2, c2rank)
BLOCK
  REAL(DFP) :: ans(2, 2, 2, 2)
  INTEGER(I4B) :: dim1, dim2, dim3, dim4
  CALL STForceVector_(test=st, c1=c1, c1rank=Scalar, c2=c, &
                      c2rank=Matrix, ans=ans, dim1=dim1, dim2=dim2, &
                      dim3=dim3, dim4=dim4, scale=0.5_DFP)
  CALL CheckMtx(ans, kk, RefF(DEL_NONE), "STForceVector_(c1, c2): scale")
END BLOCK

! Test 7: STForceVector(test, term1, c1, c1rank, c2, c2rank)
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(terms)
    ans = STForceVector(test=st, term1=terms(ii), c1=c1, c1rank=Scalar, &
                        c2=c, c2rank=Matrix)
    CALL CheckMtx(ans, 2.0_DFP * kk, RefF(terms(ii)), &
                  "STForceVector(term1="//TRIM(names(ii))//", c1, c2)")
  END DO
END BLOCK

! Test 8: STForceVector_(test, term1, c1, c1rank, c2, c2rank)
BLOCK
  REAL(DFP) :: ans(2, 2, 2, 2)
  INTEGER(I4B) :: dim1, dim2, dim3, dim4, ii
  DO ii = 1, SIZE(terms)
    CALL STForceVector_(test=st, term1=terms(ii), c1=c1, c1rank=Scalar, &
                        c2=c, c2rank=Matrix, ans=ans, dim1=dim1, &
                        dim2=dim2, dim3=dim3, dim4=dim4)
    CALL CheckMtx(ans, 2.0_DFP * kk, RefF(terms(ii)), &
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

!> Checks ans(i, j, I, a) = m(i, j) * f(I, a)
SUBROUTINE CheckMtx(ans, m, f, label)
  REAL(DFP), INTENT(IN) :: ans(:, :, :, :)
  !! computed result
  REAL(DFP), INTENT(IN) :: m(:, :)
  !! matrix coefficient
  REAL(DFP), INTENT(IN) :: f(:, :)
  !! result without a coefficient
  CHARACTER(*), INTENT(IN) :: label
  !! label of the check
  LOGICAL(LGT) :: isok
  INTEGER(I4B) :: ii, jj

  isok = ALL(SHAPE(ans) .EQ. [SHAPE(m), SHAPE(f)])
  IF (isok) THEN
    DO jj = 1, SIZE(m, 2)
      DO ii = 1, SIZE(m, 1)
        isok = isok .AND. &
               ALL(ABS(ans(ii, jj, :, :) - m(ii, jj) * f) .LT. tol)
      END DO
    END DO
  END IF
  CALL OK(isok, label)
END SUBROUTINE CheckMtx

END PROGRAM main
