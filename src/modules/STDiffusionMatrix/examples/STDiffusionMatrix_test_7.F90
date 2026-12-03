!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: Space-time diffusion matrix, vector unknown, vector coefficient
!
! The element is the same as in STDiffusionMatrix_test_1. The
! coefficients are the constant scalar s = 2 and the constant vector
! v = [1, 3]. Let S = sum_ips G G^T and c = 1 (one coefficient v) or
! c = s (coefficients s and v).
! With opt = [1] the result has nsd x 1 blocks,
! ans((i-1)*nns+I, J, a, b) = c v(i) S(I, J) Tm(a, b).
! With opt = [2] the result has 1 x nsd blocks,
! ans(I, (j-1)*nns+J, a, b) = c v(j) S(I, J) Tm(a, b).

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
USE STDiffusionMatrix_Method, ONLY: STDiffusionMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: vv(2) = [1.0_DFP, 3.0_DFP]
TYPE(STElemShapeData_) :: st(2)
TYPE(FEVariable_) :: s, v

CALL MakeST(st)
s = NodalVariable(2.0_DFP, Scalar, Constant)
v = NodalVariable(vv, Vector, Constant)

! Test 1: one vector coefficient, opt = [1]
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, k=v, krank=Vector, opt=[1])
  CALL CheckAns(ans, ColRef(1.0_DFP), "vector k, opt = [1]")
END BLOCK

! Test 2: one vector coefficient, opt = [2]
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, k=v, krank=Vector, opt=[2])
  CALL CheckAns(ans, RowRef(1.0_DFP), "vector k, opt = [2]")
END BLOCK

! Test 3: scalar and vector coefficients, opt = [1]
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, c1=s, c2=v, &
                          c1rank=Scalar, c2rank=Vector, opt=[1])
  CALL CheckAns(ans, ColRef(2.0_DFP), "scalar, vector, opt = [1]")
END BLOCK

! Test 4: scalar and vector coefficients, opt = [2]
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, c1=s, c2=v, &
                          c1rank=Scalar, c2rank=Vector, opt=[2])
  CALL CheckAns(ans, RowRef(2.0_DFP), "scalar, vector, opt = [2]")
END BLOCK

CONTAINS

!> Reference for opt = [1], size (nsd*nns, nns, nnt, nnt)
PURE FUNCTION ColRef(c) RESULT(ref)
  REAL(DFP), INTENT(IN) :: c
  !! scalar factor
  REAL(DFP) :: ref(4, 2, 2, 2)
  REAL(DFP) :: sm(2, 2), tm(2, 2)
  INTEGER(I4B) :: ii, a, b

  sm = SpaceMat()
  tm = TimeMat()
  DO b = 1, 2
    DO a = 1, 2
      DO ii = 1, 2
        ref((ii - 1) * 2 + 1:ii * 2, :, a, b) = c * vv(ii) * sm * tm(a, b)
      END DO
    END DO
  END DO
END FUNCTION ColRef

!> Reference for opt = [2], size (nns, nsd*nns, nnt, nnt)
PURE FUNCTION RowRef(c) RESULT(ref)
  REAL(DFP), INTENT(IN) :: c
  !! scalar factor
  REAL(DFP) :: ref(2, 4, 2, 2)
  REAL(DFP) :: sm(2, 2), tm(2, 2)
  INTEGER(I4B) :: jj, a, b

  sm = SpaceMat()
  tm = TimeMat()
  DO b = 1, 2
    DO a = 1, 2
      DO jj = 1, 2
        ref(:, (jj - 1) * 2 + 1:jj * 2, a, b) = c * vv(jj) * sm * tm(a, b)
      END DO
    END DO
  END DO
END FUNCTION RowRef

!> Space matrix S = sum_ips G G^T
PURE FUNCTION SpaceMat() RESULT(sm)
  REAL(DFP) :: sm(2, 2)
  REAL(DFP) :: g(2, 2)
  INTEGER(I4B) :: ips

  sm = 0.0_DFP
  DO ips = 1, 2
    g = GradN(ips)
    sm = sm + MATMUL(g, TRANSPOSE(g))
  END DO
END FUNCTION SpaceMat

!> Space-time shape data with nsd = 2, nns = 2, nips = 2, nnt = 2.
! obj(ipt) is the shape data at time point ipt.
SUBROUTINE MakeST(obj)
  TYPE(STElemShapeData_), INTENT(INOUT) :: obj(:)
  !! space-time shape data, two time points
  REAL(DFP) :: xi(2), nmat(2, 2)
  INTEGER(I4B) :: ipt, ips, a

  xi = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  nmat(1, :) = 0.5_DFP * (1.0_DFP - xi)
  nmat(2, :) = 0.5_DFP * (1.0_DFP + xi)
  DO ipt = 1, 2
    obj(ipt)%nsd = 2
    obj(ipt)%xidim = 2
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
    ALLOCATE (obj(ipt)%dNTdXt(2, 2, 2, 2))
    DO ips = 1, 2
      DO a = 1, 2
        obj(ipt)%dNTdXt(:, a, :, ips) = GradN(ips) * obj(ipt)%T(a)
      END DO
    END DO
  END DO
END SUBROUTINE MakeST

!> Spatial gradients G(I, d) of the space shape functions at point ips
PURE FUNCTION GradN(ips) RESULT(g)
  INTEGER(I4B), INTENT(IN) :: ips
  !! space integration point, 1 or 2
  REAL(DFP) :: g(2, 2)
  g(:, 1) = [-0.5_DFP, 0.5_DFP]
  g(:, 2) = [1.0_DFP, 2.0_DFP] * REAL(ips, DFP)
END FUNCTION GradN

!> Time mass matrix Tm(a, b) = sum over time points of wt jt T_a T_b
PURE FUNCTION TimeMat() RESULT(tm)
  REAL(DFP) :: tm(2, 2)
  tm = RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2]) / 6.0_DFP
END FUNCTION TimeMat

!> Checks the shape and the values of ans against ref
SUBROUTINE CheckAns(ans, ref, label)
  REAL(DFP), INTENT(IN) :: ans(:, :, :, :)
  !! result of STDiffusionMatrix
  REAL(DFP), INTENT(IN) :: ref(:, :, :, :)
  !! reference result
  CHARACTER(*), INTENT(IN) :: label
  !! label of the check
  LOGICAL(LGT) :: isok

  isok = ALL(SHAPE(ans) .EQ. SHAPE(ref))
  CALL OK(isok, label//": shape")
  IF (.NOT. isok) RETURN
  CALL OK(ALL(ABS(ans - ref) .LT. tol), label//": values")
END SUBROUTINE CheckAns

END PROGRAM main
