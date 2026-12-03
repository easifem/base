!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: Space-time diffusion matrix with a vector and a second coefficient
!
! The element is the same as in STDiffusionMatrix_test_1. The
! coefficients are the constant scalar s = 2 and the constant vectors
! v1 = [1, 3] and v2 = [2, -1].
! For a scalar and a vector, the effective tensor is s v1 v1^T.
! For two vectors, the test gradient is projected on v1 and the trial
! gradient on v2, so the effective tensor is v1 v2^T.
! The result is ans(I, J, a, b) = S(I, J) Tm(a, b), S = sum_ips G K G^T.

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
REAL(DFP), PARAMETER :: vv1(2) = [1.0_DFP, 3.0_DFP]
REAL(DFP), PARAMETER :: vv2(2) = [2.0_DFP, -1.0_DFP]
TYPE(STElemShapeData_) :: st(2)
TYPE(FEVariable_) :: s, v1, v2

CALL MakeST(st)
s = NodalVariable(2.0_DFP, Scalar, Constant)
v1 = NodalVariable(vv1, Vector, Constant)
v2 = NodalVariable(vv2, Vector, Constant)

! Test 1: scalar and vector, effective tensor s v1 v1^T
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, c1=s, c2=v1, &
                          c1rank=Scalar, c2rank=Vector)
  CALL CheckAns(ans, RefMat(2.0_DFP * Outer(vv1, vv1)), "scalar, vector")
END BLOCK

! Test 2: vector and scalar, same as scalar and vector
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, c1=v1, c2=s, &
                          c1rank=Vector, c2rank=Scalar)
  CALL CheckAns(ans, RefMat(2.0_DFP * Outer(vv1, vv1)), "vector, scalar")
END BLOCK

! Test 3: vector and vector, effective tensor v1 v2^T
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, c1=v1, c2=v2, &
                          c1rank=Vector, c2rank=Vector)
  CALL CheckAns(ans, RefMat(Outer(vv1, vv2)), "vector, vector")
END BLOCK

CONTAINS

!> Outer product u w^T of two vectors of size 2
PURE FUNCTION Outer(u, w) RESULT(m)
  REAL(DFP), INTENT(IN) :: u(2)
  !! first vector
  REAL(DFP), INTENT(IN) :: w(2)
  !! second vector
  REAL(DFP) :: m(2, 2)
  m = SPREAD(u, 2, 2) * SPREAD(w, 1, 2)
END FUNCTION Outer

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

!> Reference ans(I, J, a, b) = S(I, J) Tm(a, b), S = sum_ips G K G^T
PURE FUNCTION RefMat(kmat) RESULT(ref)
  REAL(DFP), INTENT(IN) :: kmat(2, 2)
  !! diffusion tensor K
  REAL(DFP) :: ref(2, 2, 2, 2)
  REAL(DFP) :: sm(2, 2), tm(2, 2), g(2, 2)
  INTEGER(I4B) :: ips, a, b

  sm = 0.0_DFP
  DO ips = 1, 2
    g = GradN(ips)
    sm = sm + MATMUL(MATMUL(g, kmat), TRANSPOSE(g))
  END DO
  tm = TimeMat()
  DO b = 1, 2
    DO a = 1, 2
      ref(:, :, a, b) = sm * tm(a, b)
    END DO
  END DO
END FUNCTION RefMat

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
