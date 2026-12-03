!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: Space-time force vector with a scalar and a vector coefficient
!
! The element is the same as in STForceVector_test_1. The scalar
! coefficient is the constant c1 = 2, the vector coefficient is the
! constant v = [1, 2]. The result is ans(i, I, a) = 2 v(i) f(I, a),
! where f(I, a) = 1/2 is the result without a coefficient.
!
! Test 3 calls the routine without `scale`. It checks that the default
! scale is 1.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: STElemShapeData_
USE BaseType, ONLY: Vector => TypeFEVariableVector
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
REAL(DFP), PARAMETER :: v(2) = [1.0_DFP, 2.0_DFP]
TYPE(STElemShapeData_) :: st(2)
TYPE(FEVariable_) :: c1, c2

CALL MakeST(st)
c1 = NodalVariable(2.0_DFP, Scalar, Constant)
c2 = NodalVariable(v, Vector, Constant)

! Test 1: STForceVector_(test, c1, c1rank, c2, c2rank) with scale
BLOCK
  REAL(DFP) :: ans(3, 3, 3)
  INTEGER(I4B) :: dim1, dim2, dim3
  CALL STForceVector_(test=st, c1=c1, c1rank=Scalar, c2=c2, &
                      c2rank=Vector, ans=ans, dim1=dim1, dim2=dim2, &
                      dim3=dim3, scale=1.0_DFP)
  CALL OK(ALL([dim1, dim2, dim3] .EQ. 2), &
          "STForceVector_(c1, c2): dim1, dim2, dim3")
  CALL CheckVec(ans(1:2, 1:2, 1:2), v, "STForceVector_(c1, c2)")
END BLOCK

! Test 2: STForceVector_ with scale and addContribution
BLOCK
  REAL(DFP) :: ans(2, 2, 2)
  INTEGER(I4B) :: dim1, dim2, dim3
  ans = 0.0_DFP
  CALL STForceVector_(test=st, c1=c1, c1rank=Scalar, c2=c2, &
                      c2rank=Vector, ans=ans, dim1=dim1, dim2=dim2, &
                      dim3=dim3, scale=3.0_DFP, addContribution=.TRUE.)
  CALL CheckVec(ans, 3.0_DFP * v, &
                "STForceVector_(c1, c2): scale, addContribution")
END BLOCK

! Test 3: without scale, the default scale is 1
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :)
  ans = STForceVector(test=st, c1=c1, c1rank=Scalar, c2=c2, &
                      c2rank=Vector)
  CALL CheckVec(ans, v, "STForceVector(c1, c2): default scale")
END BLOCK

CONTAINS

!> Linear space-time element on [-1, 1] x [0, 1] with 2 x 2 Gauss
! points. obj(ipt) is the shape data at time point ipt.
SUBROUTINE MakeST(obj)
  TYPE(STElemShapeData_), INTENT(INOUT) :: obj(:)
  !! space-time shape data, two time points
  REAL(DFP) :: xi(2), nmat(2, 2)
  INTEGER(I4B) :: ipt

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
    obj(ipt)%wt = 1.0_DFP
    obj(ipt)%jt = 0.5_DFP
  END DO
END SUBROUTINE MakeST

!> Checks ans(i, I, a) = c1 * w(i) / 2, with c1 = 2
SUBROUTINE CheckVec(ans, w, label)
  REAL(DFP), INTENT(IN) :: ans(:, :, :)
  !! computed result
  REAL(DFP), INTENT(IN) :: w(:)
  !! vector coefficient times scale
  CHARACTER(*), INTENT(IN) :: label
  !! label of the check
  LOGICAL(LGT) :: isok
  INTEGER(I4B) :: ii

  isok = ALL(SHAPE(ans) .EQ. [SIZE(w), 2, 2])
  IF (isok) THEN
    DO ii = 1, SIZE(w)
      isok = isok .AND. ALL(ABS(ans(ii, :, :) - w(ii)) .LT. tol)
    END DO
  END IF
  CALL OK(isok, label)
END SUBROUTINE CheckVec

END PROGRAM main
