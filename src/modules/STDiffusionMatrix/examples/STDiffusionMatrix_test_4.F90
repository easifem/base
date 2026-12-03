!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: Space-time diffusion matrix with two scalar or matrix coefficients
!
! The element is the same as in STDiffusionMatrix_test_1. The
! coefficients are the constant scalars s1 = 2 and s2 = 3 and the
! constant matrices K1 = [[1, 2], [3, 4]] and K2 = [[2, 0], [1, 1]].
! The effective tensor is the product of the two coefficients:
! s1 s2 I, s1 K1, K1 s1, or K1 K2.
! The result is ans(I, J, a, b) = S(I, J) Tm(a, b), S = sum_ips G K G^T.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: STElemShapeData_
USE FEVariable_Method, ONLY: ASSIGNMENT(=)
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE STDiffusionMatrix_Method, ONLY: STDiffusionMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: eye(2, 2) = RESHAPE([1.0_DFP, 0.0_DFP, &
                                             0.0_DFP, 1.0_DFP], [2, 2])
REAL(DFP), PARAMETER :: kk1(2, 2) = RESHAPE([1.0_DFP, 3.0_DFP, &
                                             2.0_DFP, 4.0_DFP], [2, 2])
REAL(DFP), PARAMETER :: kk2(2, 2) = RESHAPE([2.0_DFP, 1.0_DFP, &
                                             0.0_DFP, 1.0_DFP], [2, 2])
TYPE(STElemShapeData_) :: st(2)
TYPE(FEVariable_) :: s1, s2, k1, k2

CALL MakeST(st)
s1 = NodalVariable(2.0_DFP, Scalar, Constant)
s2 = NodalVariable(3.0_DFP, Scalar, Constant)
k1 = NodalVariable(kk1, Matrix, Constant)
k2 = NodalVariable(kk2, Matrix, Constant)

! Test 1: scalar and scalar, effective tensor s1 s2 I
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, c1=s1, c2=s2, &
                          c1rank=Scalar, c2rank=Scalar)
  CALL CheckAns(ans, RefMat(6.0_DFP * eye), "scalar, scalar")
END BLOCK

! Test 2: scalar and matrix, effective tensor s1 K1
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, c1=s1, c2=k1, &
                          c1rank=Scalar, c2rank=Matrix)
  CALL CheckAns(ans, RefMat(2.0_DFP * kk1), "scalar, matrix")
END BLOCK

! Test 3: matrix and scalar, same as scalar and matrix
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, c1=k1, c2=s1, &
                          c1rank=Matrix, c2rank=Scalar)
  CALL CheckAns(ans, RefMat(2.0_DFP * kk1), "matrix, scalar")
END BLOCK

! Test 4: matrix and matrix, effective tensor K1 K2
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, c1=k1, c2=k2, &
                          c1rank=Matrix, c2rank=Matrix)
  CALL CheckAns(ans, RefMat(MATMUL(kk1, kk2)), "matrix, matrix")
END BLOCK

CONTAINS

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
  REAL(DFP) :: s(2, 2), tm(2, 2), g(2, 2)
  INTEGER(I4B) :: ips, a, b

  s = 0.0_DFP
  DO ips = 1, 2
    g = GradN(ips)
    s = s + MATMUL(MATMUL(g, kmat), TRANSPOSE(g))
  END DO
  tm = TimeMat()
  DO b = 1, 2
    DO a = 1, 2
      ref(:, :, a, b) = s * tm(a, b)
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
