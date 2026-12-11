!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Space-time diffusion matrix with a vector and a matrix coefficient
!
! The element is the same as in STDiffusionMatrix_test_1. The
! coefficients are the constant vector v = [1, 3] and the constant matrix
! K = [[1, 2], [3, 4]].
! For a vector and a matrix, the gradients are projected on
! c = v^T K = [10, 14].
! For a matrix and a vector, they are projected on c = K v = [7, 15].
! In both cases the effective tensor is c c^T.
! The result is ans(I, J, a, b) = S(I, J) Tm(a, b),
! S = sum_ips G c c^T G^T.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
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

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: vv(2) = [1.0_DFP, 3.0_DFP]
REAL(DFP), PARAMETER :: kk(2, 2) = RESHAPE([1.0_DFP, 3.0_DFP, &
                                            2.0_DFP, 4.0_DFP], [2, 2])
REAL(DFP), PARAMETER :: cvk(2) = [10.0_DFP, 14.0_DFP]
REAL(DFP), PARAMETER :: ckv(2) = [7.0_DFP, 15.0_DFP]
TYPE(STElemShapeData_) :: st(2)
TYPE(FEVariable_) :: v, k

CALL MakeST(st)
v = NodalVariable(vv, Vector, Constant)
k = NodalVariable(kk, Matrix, Constant)

! Test 1: vector and matrix, c = v^T K
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, c1=v, c2=k, &
                          c1rank=Vector, c2rank=Matrix)
  CALL CheckAns(ans, RefMat(cvk), "vector, matrix")
END BLOCK

! Test 2: matrix and vector, c = K v
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, c1=k, c2=v, &
                          c1rank=Matrix, c2rank=Vector)
  CALL CheckAns(ans, RefMat(ckv), "matrix, vector")
END BLOCK

! Test 3: two diagonal copies
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, c1=v, c2=k, &
                          c1rank=Vector, c2rank=Matrix, opt=2_I4B)
  CALL CheckAns(ans, TwoCopies(RefMat(cvk)), "vector, matrix, opt")

  ans = STDiffusionMatrix(test=st, trial=st, c1=k, c2=v, &
                          c1rank=Matrix, c2rank=Vector, opt=2_I4B)
  CALL CheckAns(ans, TwoCopies(RefMat(ckv)), "matrix, vector, opt")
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

!> Reference ans(I, J, a, b) = S(I, J) Tm(a, b), S = sum_ips G c c^T G^T
PURE FUNCTION RefMat(c) RESULT(ref)
  REAL(DFP), INTENT(IN) :: c(2)
  !! vector on which the gradients are projected
  REAL(DFP) :: ref(2, 2, 2, 2)
  REAL(DFP) :: sm(2, 2), tm(2, 2), p(2)
  INTEGER(I4B) :: ips, a, b

  sm = 0.0_DFP
  DO ips = 1, 2
    p = MATMUL(GradN(ips), c)
    sm = sm + SPREAD(p, 2, 2) * SPREAD(p, 1, 2)
  END DO
  tm = TimeMat()
  DO b = 1, 2
    DO a = 1, 2
      ref(:, :, a, b) = sm * tm(a, b)
    END DO
  END DO
END FUNCTION RefMat

!> Two diagonal copies of m in the first two dimensions
PURE FUNCTION TwoCopies(m) RESULT(ref)
  REAL(DFP), INTENT(IN) :: m(2, 2, 2, 2)
  !! matrix to copy
  REAL(DFP) :: ref(4, 4, 2, 2)
  ref = 0.0_DFP
  ref(1:2, 1:2, :, :) = m
  ref(3:4, 3:4, :, :) = m
END FUNCTION TwoCopies

!> Checks the shape and the values of ans against ref
SUBROUTINE CheckAns(ans, ref, label)
  REAL(DFP), ALLOCATABLE, INTENT(IN) :: ans(:, :, :, :)
  !! result of STDiffusionMatrix
  REAL(DFP), INTENT(IN) :: ref(:, :, :, :)
  !! reference result
  CHARACTER(*), INTENT(IN) :: label
  !! label of the check
  LOGICAL(LGT) :: isok

  isok = ALLOCATED(ans)
  IF (isok) isok = ALL(SHAPE(ans) .EQ. SHAPE(ref))
  CALL OK(isok, label//": shape")
  IF (.NOT. isok) RETURN
  CALL OK(ALL(ABS(ans - ref) .LT. tol), label//": values")
END SUBROUTINE CheckAns

END PROGRAM main
