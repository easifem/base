!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: Space-time diffusion matrix, vector unknown, scalar coefficient
!
! The element is the same as in STDiffusionMatrix_test_1. The
! coefficients are the constant scalars s1 = 2 and s2 = 3.
! With opt = [1] the result has nsd x nsd blocks,
! ans((i-1)*nns+I, (j-1)*nns+J, a, b)
!   = c Tm(a, b) sum_ips G(I, i) G(J, j),
! where c is s1 or s1 s2. With opt = [2] the indices i and j of G
! are swapped: c Tm(a, b) sum_ips G(I, j) G(J, i).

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
TYPE(STElemShapeData_) :: st(2)
TYPE(FEVariable_) :: s1, s2

CALL MakeST(st)
s1 = NodalVariable(2.0_DFP, Scalar, Constant)
s2 = NodalVariable(3.0_DFP, Scalar, Constant)

! Test 1: one scalar coefficient, opt = [1]
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, k=s1, krank=Scalar, opt=[1])
  CALL CheckAns(ans, BlockRef(2.0_DFP, 1), "scalar k, opt = [1]")
END BLOCK

! Test 2: one scalar coefficient, opt = [2]
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, k=s1, krank=Scalar, opt=[2])
  CALL CheckAns(ans, BlockRef(2.0_DFP, 2), "scalar k, opt = [2]")
END BLOCK

! Test 3: two scalar coefficients, opt = [1]
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, c1=s1, c2=s2, &
                          c1rank=Scalar, c2rank=Scalar, opt=[1])
  CALL CheckAns(ans, BlockRef(6.0_DFP, 1), "scalar, scalar, opt = [1]")
END BLOCK

! Test 4: two scalar coefficients, opt = [2]
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, c1=s1, c2=s2, &
                          c1rank=Scalar, c2rank=Scalar, opt=[2])
  CALL CheckAns(ans, BlockRef(6.0_DFP, 2), "scalar, scalar, opt = [2]")
END BLOCK

CONTAINS

!> Reference block matrix of size (nsd*nns, nsd*nns, nnt, nnt)
PURE FUNCTION BlockRef(c, opt) RESULT(ref)
  REAL(DFP), INTENT(IN) :: c
  !! scalar factor
  INTEGER(I4B), INTENT(IN) :: opt
  !! 1 or 2, see the file summary
  REAL(DFP) :: ref(4, 4, 2, 2)
  REAL(DFP) :: g(2, 2), tm(2, 2), blk(2, 2)
  INTEGER(I4B) :: ips, ii, jj, a, b

  tm = TimeMat()
  DO jj = 1, 2
    DO ii = 1, 2
      blk = 0.0_DFP
      DO ips = 1, 2
        g = GradN(ips)
        IF (opt .EQ. 1) THEN
          blk = blk + SPREAD(g(:, ii), 2, 2) * SPREAD(g(:, jj), 1, 2)
        ELSE
          blk = blk + SPREAD(g(:, jj), 2, 2) * SPREAD(g(:, ii), 1, 2)
        END IF
      END DO
      DO b = 1, 2
        DO a = 1, 2
          ref((ii - 1) * 2 + 1:ii * 2, (jj - 1) * 2 + 1:jj * 2, a, b) = &
            c * blk * tm(a, b)
        END DO
      END DO
    END DO
  END DO
END FUNCTION BlockRef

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
