!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: Space-time diffusion matrix with a scalar coefficient
!
! The element is the same as in STDiffusionMatrix_test_1. The
! coefficient is the constant scalar k = 2. The result is
! ans(I, J, a, b) = k S(I, J) Tm(a, b), where S = sum_ips G G^T.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: FEVariable_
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
TYPE(STElemShapeData_) :: st(2)
TYPE(FEVariable_) :: k

CALL MakeST(st)
k = NodalVariable(2.0_DFP, Scalar, Constant)

! Test 1: scalar coefficient
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, k=k, krank=Scalar)
  CALL CheckAns(ans, 2.0_DFP * RefMat(eye), "scalar k")
END BLOCK

! Test 2: scalar coefficient with opt = 2 (two diagonal copies)
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  LOGICAL(LGT) :: isok

  ans = STDiffusionMatrix(test=st, trial=st, k=k, krank=Scalar, opt=2)
  isok = ALL(SHAPE(ans) .EQ. [4, 4, 2, 2])
  CALL OK(isok, "scalar k, opt = 2: shape")
  IF (isok) THEN
    CALL OK(ALL(ABS(ans(3:4, 3:4, :, :) - 2.0_DFP * RefMat(eye)) &
                .LT. tol), "scalar k, opt = 2: second diagonal block")
  END IF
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
