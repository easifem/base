!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: ForceVector_ from shape data, with scale and addContribution
!
! The element is a linear line element on [0, 2] built by hand with a
! 2-point Gauss rule. Then int N_I = [1, 1], and for the nodal scalar
! c = [2, 4] the integral int c N_I is [8/3, 10/3]. The caller gives
! ans; tsize (or nrow, ncol, dim1-3) returns the part that was written.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE ForceVector_Method, ONLY: ForceVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: fc(2) = [8.0_DFP, 10.0_DFP] / 3.0_DFP
TYPE(ElemShapeData_) :: elemsd
TYPE(FEVariable_) :: cnodal, cconst, cvec, cmat
REAL(DFP) :: vec(2), mat(2, 2)

CALL LineElement(2.0_DFP, elemsd)
vec = [1.0_DFP, 2.0_DFP]
mat = RESHAPE([1.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP], [2, 2])
cnodal = NodalVariable([2.0_DFP, 4.0_DFP], Scalar, Space)
cconst = QuadratureVariable(3.0_DFP, Scalar, Constant)
cvec = QuadratureVariable(vec, Vector, Constant)
cmat = QuadratureVariable(mat, Matrix, Constant)

! Test 1: int N_I, then scale and addContribution
BLOCK
  REAL(DFP) :: ans(3)
  INTEGER(I4B) :: tsize

  ans = -1.0_DFP
  CALL ForceVector_(test=elemsd, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 2, "no coefficient: tsize = nns")
  CALL OK(ALL(ABS(ans(1:2) - 1.0_DFP) .LT. tol), "no coefficient: int N")
  CALL OK(ABS(ans(3) + 1.0_DFP) .LT. tol, "no coefficient: ans(3) kept")

  CALL ForceVector_(test=elemsd, ans=ans, tsize=tsize, scale=2.0_DFP, &
                    addContribution=.TRUE.)
  CALL OK(ALL(ABS(ans(1:2) - 3.0_DFP) .LT. tol), &
          "no coefficient: ans + 2 int N")
END BLOCK

! Test 2: scalar FEVariable c
BLOCK
  REAL(DFP) :: ans(2)
  INTEGER(I4B) :: tsize

  CALL ForceVector_(test=elemsd, c=cnodal, crank=Scalar, ans=ans, &
                    tsize=tsize)
  CALL OK(tsize .EQ. 2 .AND. ALL(ABS(ans - fc) .LT. tol), "scalar c: M c")

  CALL ForceVector_(test=elemsd, c=cnodal, crank=Scalar, ans=ans, &
                    tsize=tsize, scale=-1.0_DFP, addContribution=.TRUE.)
  CALL OK(ALL(ABS(ans) .LT. tol), "scalar c: scale -1 cancels ans")
END BLOCK

! Test 3: vector FEVariable c, ans(i, I)
BLOCK
  REAL(DFP) :: ans(3, 3)
  INTEGER(I4B) :: nrow, ncol

  CALL ForceVector_(test=elemsd, c=cvec, crank=Vector, ans=ans, &
                    nrow=nrow, ncol=ncol, scale=2.0_DFP)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "vector c: nrow, ncol")
  CALL OK(ALL(ABS(ans(1:2, 1) - 2.0_DFP * vec) .LT. tol) .AND. &
          ALL(ABS(ans(1:2, 2) - 2.0_DFP * vec) .LT. tol), &
          "vector c: 2 c_i int N_I")
END BLOCK

! Test 4: matrix FEVariable c, ans(i, j, I)
BLOCK
  REAL(DFP) :: ans(2, 2, 2)
  INTEGER(I4B) :: dim1, dim2, dim3

  CALL ForceVector_(test=elemsd, c=cmat, crank=Matrix, ans=ans, &
                    dim1=dim1, dim2=dim2, dim3=dim3)
  CALL OK(dim1 .EQ. 2 .AND. dim2 .EQ. 2 .AND. dim3 .EQ. 2, &
          "matrix c: dim1, dim2, dim3")
  CALL OK(ALL(ABS(ans(:, :, 1) - mat) .LT. tol), "matrix c: c_ij int N_I")
END BLOCK

! Test 5: two scalars c1 c2
BLOCK
  REAL(DFP) :: ans(2)
  INTEGER(I4B) :: tsize

  CALL ForceVector_(test=elemsd, c1=cconst, c1rank=Scalar, c2=cnodal, &
                    c2rank=Scalar, ans=ans, tsize=tsize)
  CALL OK(ALL(ABS(ans - 3.0_DFP * fc) .LT. tol), "c1 c2: 3 M c")
END BLOCK

! Test 6: scalar times vector
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol

  CALL ForceVector_(test=elemsd, c1=cconst, c1rank=Scalar, c2=cvec, &
                    c2rank=Vector, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ALL(ABS(ans(:, 2) - 3.0_DFP * vec) .LT. tol), &
          "c1 c2_i: 3 c_i int N_I")
END BLOCK

! Test 7: scalar times matrix
BLOCK
  REAL(DFP) :: ans(2, 2, 2)
  INTEGER(I4B) :: dim1, dim2, dim3

  CALL ForceVector_(test=elemsd, c1=cconst, c1rank=Scalar, c2=cmat, &
                    c2rank=Matrix, ans=ans, dim1=dim1, dim2=dim2, &
                    dim3=dim3)
  CALL OK(ALL(ABS(ans(:, :, 2) - 3.0_DFP * mat) .LT. tol), &
          "c1 c2_ij: 3 c_ij int N_I")
END BLOCK

! Test 8: c given at quadrature points
BLOCK
  REAL(DFP) :: ans(2), cq(2)
  INTEGER(I4B) :: tsize

  cq = MATMUL([2.0_DFP, 4.0_DFP], elemsd%N)
  CALL ForceVector_(test=elemsd, c=cq, ans=ans, tsize=tsize)
  CALL OK(ALL(ABS(ans - fc) .LT. tol), "c at points: M c")

  CALL ForceVector_(test=elemsd, c=cq, ans=ans, tsize=tsize, &
                    scale=0.5_DFP, addContribution=.TRUE.)
  CALL OK(ALL(ABS(ans - 1.5_DFP * fc) .LT. tol), &
          "c at points: ans + 0.5 M c")
END BLOCK

CONTAINS

! Linear line element [0, elen] with a 2-point Gauss rule
SUBROUTINE LineElement(elen, esd)
  REAL(DFP), INTENT(IN) :: elen
  TYPE(ElemShapeData_), INTENT(INOUT) :: esd
  REAL(DFP) :: xi(2)
  INTEGER(I4B) :: ips

  xi = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  esd%nsd = 1
  esd%xidim = 1
  esd%nns = 2
  esd%nips = 2
  ALLOCATE (esd%N(2, 2), esd%ws(2), esd%js(2), esd%thickness(2))
  esd%ws = 1.0_DFP
  esd%js = elen / 2.0_DFP
  esd%thickness = 1.0_DFP
  DO ips = 1, 2
    esd%N(1, ips) = 0.5_DFP * (1.0_DFP - xi(ips))
    esd%N(2, ips) = 0.5_DFP * (1.0_DFP + xi(ips))
  END DO
END SUBROUTINE LineElement

END PROGRAM main
