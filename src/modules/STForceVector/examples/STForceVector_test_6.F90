!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: Space-time force vector with the projection of dNTdXt
!
! The element is the same as in STForceVector_test_1, with nsd = 1.
! The projection vector is the constant p = [3]. The projection of
! dNTdXt on p is 3 dNTdx, so the base result is
!
! P(I, a) = 3 * s(I) * t(a), with s = [-1, 1] and t = [1/2, 1/2].
!
! The other coefficients are constants: the scalars c2 = 2 and c3 = 3,
! the vector v = [1, 2] and the matrix k = [[1, 2], [3, 4]].

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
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
REAL(DFP), PARAMETER :: kk(2, 2) = RESHAPE([1.0_DFP, 3.0_DFP, &
                                            2.0_DFP, 4.0_DFP], [2, 2])
CHARACTER(*), PARAMETER :: proj = "dNTdXt"
TYPE(STElemShapeData_) :: st(2)
TYPE(FEVariable_) :: p, cs2, cs3, cv, cm
REAL(DFP) :: pref(2, 2)

CALL MakeST(st)
p = NodalVariable([3.0_DFP], Vector, Constant)
cs2 = NodalVariable(2.0_DFP, Scalar, Constant)
cs3 = NodalVariable(3.0_DFP, Scalar, Constant)
cv = NodalVariable(v, Vector, Constant)
cm = NodalVariable(kk, Matrix, Constant)
pref = 3.0_DFP * SPREAD([-1.0_DFP, 1.0_DFP], 2, 2) * 0.5_DFP

! Test 1: projection only, STForceVector and STForceVector_
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: ans2(3, 3), temp(2, 2)
  INTEGER(I4B) :: nrow, ncol
  ans = STForceVector(test=st, projection=proj, c=p, crank=Vector)
  CALL CheckMat(ans, pref, "STForceVector(projection, c)")
  ans2 = 1.0_DFP
  CALL STForceVector_(test=st, projection=proj, c=p, crank=Vector, &
                      ans=ans2, nrow=nrow, ncol=ncol, temp=temp, &
                      scale=2.0_DFP, addContribution=.TRUE.)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, &
          "STForceVector_(projection, c): nrow, ncol")
  CALL CheckMat(ans2(1:2, 1:2), 1.0_DFP + 2.0_DFP * pref, &
                "STForceVector_(projection, c): scale, addContribution")
END BLOCK

! Test 2: projection times a scalar c2
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: ans2(2, 2), temp(2, 2)
  INTEGER(I4B) :: nrow, ncol
  ans = STForceVector(test=st, projection=proj, c1=p, c1rank=Vector, &
                      c2=cs2, c2rank=Scalar)
  CALL CheckMat(ans, 2.0_DFP * pref, "STForceVector(projection, c1, c2)")
  CALL STForceVector_(test=st, projection=proj, c1=p, c1rank=Vector, &
                      c2=cs2, c2rank=Scalar, ans=ans2, nrow=nrow, &
                      ncol=ncol, temp=temp)
  CALL CheckMat(ans2, 2.0_DFP * pref, &
                "STForceVector_(projection, c1, c2)")
END BLOCK

! Test 3: projection times a vector c2
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :)
  REAL(DFP) :: ans2(2, 2, 2), temp(2, 2)
  INTEGER(I4B) :: dim1, dim2, dim3
  ans = STForceVector(test=st, projection=proj, c1=p, c1rank=Vector, &
                      c2=cv, c2rank=Vector)
  CALL CheckVec(ans, v, pref, "STForceVector(projection, c1, vector c2)")
  CALL STForceVector_(test=st, projection=proj, c1=p, c1rank=Vector, &
                      c2=cv, c2rank=Vector, ans=ans2, dim1=dim1, &
                      dim2=dim2, dim3=dim3, temp=temp)
  CALL CheckVec(ans2, v, pref, &
                "STForceVector_(projection, c1, vector c2)")
END BLOCK

! Test 4: projection times a matrix c2
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  REAL(DFP) :: ans2(2, 2, 2, 2), temp(2, 2)
  INTEGER(I4B) :: dim1, dim2, dim3, dim4
  ans = STForceVector(test=st, projection=proj, c1=p, c1rank=Vector, &
                      c2=cm, c2rank=Matrix)
  CALL CheckMtx(ans, kk, pref, "STForceVector(projection, c1, matrix c2)")
  CALL STForceVector_(test=st, projection=proj, c1=p, c1rank=Vector, &
                      c2=cm, c2rank=Matrix, ans=ans2, dim1=dim1, &
                      dim2=dim2, dim3=dim3, dim4=dim4, temp=temp)
  CALL CheckMtx(ans2, kk, pref, &
                "STForceVector_(projection, c1, matrix c2)")
END BLOCK

! Test 5: projection times two scalars c2 and c3
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: ans2(2, 2), temp(2, 2)
  INTEGER(I4B) :: nrow, ncol
  ans = STForceVector(test=st, projection=proj, c1=p, c1rank=Vector, &
                      c2=cs2, c2rank=Scalar, c3=cs3, c3rank=Scalar)
  CALL CheckMat(ans, 6.0_DFP * pref, &
                "STForceVector(projection, c1, c2, c3)")
  CALL STForceVector_(test=st, projection=proj, c1=p, c1rank=Vector, &
                      c2=cs2, c2rank=Scalar, c3=cs3, c3rank=Scalar, &
                      ans=ans2, nrow=nrow, ncol=ncol, temp=temp)
  CALL CheckMat(ans2, 6.0_DFP * pref, &
                "STForceVector_(projection, c1, c2, c3)")
END BLOCK

! Test 6: projection times a scalar c2 and a vector c3
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :)
  REAL(DFP) :: ans2(2, 2, 2), temp(2, 2)
  INTEGER(I4B) :: dim1, dim2, dim3
  ans = STForceVector(test=st, projection=proj, c1=p, c1rank=Vector, &
                      c2=cs2, c2rank=Scalar, c3=cv, c3rank=Vector)
  CALL CheckVec(ans, 2.0_DFP * v, pref, &
                "STForceVector(projection, c1, c2, vector c3)")
  CALL STForceVector_(test=st, projection=proj, c1=p, c1rank=Vector, &
                      c2=cs2, c2rank=Scalar, c3=cv, c3rank=Vector, &
                      ans=ans2, dim1=dim1, dim2=dim2, dim3=dim3, &
                      temp=temp)
  CALL CheckVec(ans2, 2.0_DFP * v, pref, &
                "STForceVector_(projection, c1, c2, vector c3)")
END BLOCK

! Test 7: projection times a scalar c2 and a matrix c3
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  REAL(DFP) :: ans2(2, 2, 2, 2), temp(2, 2)
  INTEGER(I4B) :: dim1, dim2, dim3, dim4
  ans = STForceVector(test=st, projection=proj, c1=p, c1rank=Vector, &
                      c2=cs2, c2rank=Scalar, c3=cm, c3rank=Matrix)
  CALL CheckMtx(ans, 2.0_DFP * kk, pref, &
                "STForceVector(projection, c1, c2, matrix c3)")
  CALL STForceVector_(test=st, projection=proj, c1=p, c1rank=Vector, &
                      c2=cs2, c2rank=Scalar, c3=cm, c3rank=Matrix, &
                      ans=ans2, dim1=dim1, dim2=dim2, dim3=dim3, &
                      dim4=dim4, temp=temp)
  CALL CheckMtx(ans2, 2.0_DFP * kk, pref, &
                "STForceVector_(projection, c1, c2, matrix c3)")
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
    obj(ipt)%wt = 1.0_DFP
    obj(ipt)%jt = 0.5_DFP
    ALLOCATE (obj(ipt)%dNTdXt(2, 2, 1, 2))
    DO ips = 1, 2
      DO a = 1, 2
        obj(ipt)%dNTdXt(:, a, 1, ips) = dndx * obj(ipt)%T(a)
      END DO
    END DO
  END DO
END SUBROUTINE MakeST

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

!> Checks ans(i, I, a) = w(i) * f(I, a)
SUBROUTINE CheckVec(ans, w, f, label)
  REAL(DFP), INTENT(IN) :: ans(:, :, :)
  !! computed result
  REAL(DFP), INTENT(IN) :: w(:)
  !! vector coefficient
  REAL(DFP), INTENT(IN) :: f(:, :)
  !! result without the vector coefficient
  CHARACTER(*), INTENT(IN) :: label
  !! label of the check
  LOGICAL(LGT) :: isok
  INTEGER(I4B) :: ii

  isok = ALL(SHAPE(ans) .EQ. [SIZE(w), SIZE(f, 1), SIZE(f, 2)])
  IF (isok) THEN
    DO ii = 1, SIZE(w)
      isok = isok .AND. ALL(ABS(ans(ii, :, :) - w(ii) * f) .LT. tol)
    END DO
  END IF
  CALL OK(isok, label)
END SUBROUTINE CheckVec

!> Checks ans(i, j, I, a) = m(i, j) * f(I, a)
SUBROUTINE CheckMtx(ans, m, f, label)
  REAL(DFP), INTENT(IN) :: ans(:, :, :, :)
  !! computed result
  REAL(DFP), INTENT(IN) :: m(:, :)
  !! matrix coefficient
  REAL(DFP), INTENT(IN) :: f(:, :)
  !! result without the matrix coefficient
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
